import Lean.Elab.Command
import Lean.Util.CollectAxioms
import Lean.Elab.Tactic.Guard
import Concrete
import ConcreteChecks.IndependentSpec.Agreement
import ConcreteChecks.IndependentSpec.Compare
import ConcreteChecks.Yaml

/-!
# The slice-0 trust report (ROADMAP R-0763)

The report has two parts, both generated, never written by hand, and gated together
(coordinator ruling of 2026-12-11, `docs/decisions.md`):

* the summary `docs/slice0/TRUST_REPORT.txt`, at most `pageLines` lines of at most `pageColumns`
  characters: the end theorem (`Concrete.Premises.endTheorem`, the root over the bytes
  `concrete build` reads of the composed theorem's chain) and the composed theorem it restates,
  the trusted base in one list, the premise counts by trust class with the catalog premises open
  from the composed theorem to a running LCB image (`Concrete.Premises.composed`), what is tested
  only, what is not covered and the open issues by id. Its first line names the appendix.
* the appendix `docs/slice0/TRUST_REPORT_APPENDIX.txt`: every claim and every premise in full.

`render` prints both from what `measure` reads out of the Lean environment and the checkout;
`gate` compares the committed files with them. `scripts/checks/compiler/trust_report_gate.lean`
runs the gate with `main`, which never writes, in CI's `Proof axioms` job;
`scripts/checks/compiler/trust_report.lean` regenerates both with `regenerate` and then runs the
same gate.

Where each part comes from:

* **Proved.** The chain roots, driver theorems and byte roots of `Concrete.Driver.chains` with their
  registered statements, the composed theorem's image step (`Concrete.Premises.composed`), the
  discharged premises (`Concrete.Premises.discharges`) and `extraClaims`. Each claim is rendered
  from its elaborated type: the type with the definitions of the statement layer
  (`statementLayer`) unfolded at its conclusion, pretty-printed canonically (`canonical`: full
  names, no open namespaces, fixed width). Its hypotheses, the conditions inside its conclusion
  and the proposition fields of its arguments are read from that expansion; its text is the first
  paragraph of its docstring; its axioms are collected from its proof term.
* **Assumed.** Exactly the catalog `Concrete.Premises.all`: each premise's id, trust class, the
  status `Concrete.Premises.assumed` (the report claims no retirement or exemption of a premise, and
  a discharge only as a proved discharge theorem above; check 2 compares the premise section and the
  summary's item on the catalog line for line with the gate's own texts), its catalog statement
  verbatim, and the docstrings of the declarations it locates and of the structure fields their
  definitions read.
* **Fingerprints.** Every claim, premise, named definition and reported `#guard` carries a
  fingerprint (`fingerprint`): a hash over the cone of declarations its roots reach, each
  declaration's type, its body (function and proposition definitions alike) and its constructors'
  names and types. The walk follows every declaration by the module that declares it (`followed`):
  all modules but those of Lean's own toolchain (`toolchainRoots`, pinned by `lean-toolchain`), so
  private declarations, instances and the pinned and vendored libraries a statement reaches are in
  its cone. The bodies of `subjects`, the compiler under proof, are not followed: a theorem about it
  holds of its current body by the kernel, and a changed compiler does not change what the
  statement says. A change of meaning anywhere else in the cone changes the fingerprint, so the
  committed files go stale and the gate fails until they are regenerated and their diff reviewed.
* **Re-checks.** Each independent checker names the workflow job and the exact step that runs it
  (`Checker.step`), the job's condition and runner, and the script lines that step's command
  runs. The gate reads the workflow as YAML (`ConcreteChecks.Yaml.parse`, which refuses what it
  does not read) and compares structured data (`checkerCheck`): the job has only the keys
  `jobKeys`, with its name, condition and runner, and exactly one step equal, as a mapping, to the
  stated one. The appendix prints each job's fingerprint, a hash of the job as read with its
  YAML aliases replaced by what they name, so any change to the job makes the files stale. The re-check of the final
  roots (`RootRecheck`, R-0762) runs in a workflow of its own on an architecture matrix; the gate
  compares its triggers, job keys, matrix, defaults, runner and step the same way
  (`rootRecheckCheck`), checks that it is no required check, and fingerprints its job.
* **Live checks.** A test reporting a `#guard` names its file and its term (`Guard`); the gate
  parses the file with Lean's parser, replays its scope commands and elaborates each `#guard` there
  (`liveGuards`), so a guard commented out, placed after `#exit` or of another term fails it.
* **Trusted outside the catalog, tested only, not covered, open issues, reviewer packet** are data
  here, anchored where they report a recorded result: each `Anchor` is a file and an exact text
  that must occur in it. Every named CI job must be a line of `required-checks.txt` and every
  named path must exist. `flake.lock` must parse with no duplicate key. Their descriptions are
  `Concrete.Premises.Prose`: free text and the declarations it names, never a premise. Check 8
  refuses prose in the report's data, the catalog prose included, that names a premise, contains a
  premise-status word or names a declaration the environment lacks (`Concrete.Premises.Prose.refusals`,
  the one function the premise catalog gate also applies). It refuses a premise id or such a word
  in every docstring the report quotes, complete as Lean returns it (no docstring or paragraph is
  exempt), and anywhere on a page outside what the gate computes at the place it puts it
  (`withoutComputed`: the appendix's premise section and each section-A claim block equal to the
  gate's `expectedClaimEntry` at its position, and the summary's catalog item where it belongs):
  a premise is mentioned only on lines the gate computes. Both
  scans read text through one function (`Concrete.Premises.scanTexts`): the text with its Markdown
  links replaced by their text and its inline HTML tags of a fixed list removed, then each removed
  tag's own text and each removed link's destination; in each, character references decoded and
  format characters dropped. The status scan matches phrases on words, maximal runs of ASCII letters
  and digits, case folded (`Concrete.Premises.scanWords`); the id scan, with the Markdown markers
  `*`, `~`, backtick and backslash dropped, on runs of letters, digits and `_`
  (`Concrete.Premises.scanIdentifiers`).

Both files are plain text: the summary's budget is a fixed geometry, which Markdown reflows. The
appendix prints catalog statements verbatim, and one of them names declarations Markdown prose may
only point to (the R-0754 pointer rule of `scripts/checks/lib/doc_links.py`); that rule targets
hand-written restatements that drift, and these files are regenerated from Lean and gated.
-/

namespace ConcreteChecks.TrustReport

open Lean Elab Command Meta Concrete

/-- The summary's budget: at most `pageLines` lines of at most `pageColumns` characters (the
coordinator's ruling: about 60 lines of at most 100 columns; 74 since the summary says who checks a build,
which the owner's ruling of 2026-12-30 requires it to state). The appendix has no line budget; it
is wrapped at `pageColumns`. -/
def pageLines : Nat := 74
def pageColumns : Nat := 100

/-- The committed paths of the summary and the appendix. -/
def summaryPath : String := "docs/slice0/TRUST_REPORT.txt"
def appendixPath : String := "docs/slice0/TRUST_REPORT_APPENDIX.txt"

/-! ## The report's data -/

/-- A proved claim: the theorem and the Lean statement it is registered to prove, if any. -/
structure Claim where
  theoremName : Name
  statement : Option Name

/-- The theorems the registry names, with their registered statements, in page order: chain roots,
driver theorems and roots over the bytes `concrete build` reads (`Driver.chains`), the composed
theorem and its image step, the discharges. -/
def registeredClaims : List Claim :=
  ((Driver.chains.flatMap fun c => [(c.root, c.rootStatement), (c.driver.1, c.driver.2)] ++ c.bytes.toList) ++
    Premises.composed.flatMap (fun c => [(c.theoremName, c.proposition), (c.imageTheorem, c.imageStatement)]) ++
    Premises.discharges.map (fun d => (d.theoremName, d.proposition))).eraseDups.map
    fun (t, s) => ⟨t, some s⟩

/-- Proved claims no statement registry pairs with a statement: the traced LCB source-to-image
composition (the last of `Native.tracedLinks .lcb`), the image step of a build with an
image-validated receipt and of a published image the kernel checked, the refusal theorems and the decided default of the SSA work budget
(R-0759), and the proved parts of the independent-semantics comparison (R-0758). -/
def extraClaims : List Claim :=
  [``Concrete.Native.lcb_tracedImage, `Concrete.NativeImage.Receipt.issue_bytes_image,
   `Concrete.Native.Verify.lcbImage_sound,
   `Concrete.Driver.Refusals.refusal_sound, `Concrete.Driver.Refusals.refusal_complete,
   `Concrete.Driver.Refusals.forbids_unique, `Concrete.Driver.Refusals.forbidsAt_unique,
   `Concrete.Driver.Refusals.not_forbids_of_ok, `Concrete.Driver.NoOverRefusal.accepted_or_stopped,
   `Concrete.Driver.ManifestRefusals.decodeManifest_refused, `Concrete.Driver.defaultBudgetIsDecided,
   `ConcreteChecks.IndependentSpec.Agreement.decode_agrees,
   `ConcreteChecks.IndependentSpec.Agreement.run_agree,
   `ConcreteChecks.IndependentSpec.Agreement.fragment_agrees].map (⟨·, none⟩)

/-- The compiler under proof: definitions whose bodies a fingerprint does not follow. -/
def subjects : List Name := [``Concrete.Driver.production, ``Concrete.Driver.run]

/-- The statement layer: definitions unfolded at a claim's conclusion when it is rendered. The
registered statements and premise propositions live in `Concrete.Premises`; the composer's image
conclusion `Concrete.Chain.SourceImage` states the traced image claims and the LLVM one, over the
source program `Concrete.Chain.SourceProgram` reads from the input. -/
def statementLayer : List Name :=
  [`Concrete.Premises, ``Concrete.Chain.SourceImage, ``Concrete.Chain.SourceProgram]

/-- A file and a text that must occur in it, exactly. -/
structure Anchor where
  path : String
  text : String

/-- The files whose anchors are code: an anchor there must start a line (`anchorOccurs`). -/
def codeSuffixes : List String := [".sh", ".nix", ".yml"]

/-- The workflow every CI claim of the report reads. -/
def workflow : String := ".github/workflows/lean_action_ci.yml"

/-- The kernel audit (owner, 2026-12-30), which runs the re-checks no landing does and gates every
release: its workflow, its triggers and the job whose success is the audit's. -/
def auditWorkflow : String := ".github/workflows/kernel-audit.yml"
def auditTriggers : String :=
  "schedule:\n  - cron: \"47 2 * * *\"\npush:\n  tags:\n    - 'v*'\nworkflow_dispatch:\n"
def auditAggregate : String := "kernel-audit"

/-- The workflow's triggers (its `on:` value, as YAML), which the checkers' `when` texts describe. -/
def workflowTriggers : String :=
  "push:\n  branches: [main]\npull_request:\nmerge_group:\n  types: [checks_requested]\nworkflow_dispatch:\n"

/-- The architecture of `linuxRunner`'s machines, on which every library re-check (`checkers`) runs. -/
def checkerArch : String := "x86-64"

/-- The runner (the `runs-on:` value) every x86-64 Linux proof job of the workflow has. -/
def linuxRunner : String :=
  r#"${{ ((github.event_name == 'push' || github.event_name == 'workflow_dispatch') && vars.CONCRETE_SELF_HOSTED == 'true') && fromJSON('["self-hosted","linux","x64","concrete"]') || 'ubuntu-latest' }}"#

/-- The keys a checker's job may have: any other (`continue-on-error`, `strategy`, `env`,
`defaults`, `container`, ...) could change whether or how its step runs, so the gate refuses it. -/
def jobKeys : List String := ["name", "if", "needs", "runs-on", "timeout-minutes", "steps"]

/-- The library roots a claim can live in (`lakefile.toml`'s libraries; `ConcreteChecks` is the
library globbing `ConcreteChecks.+`). -/
def libraries : List Name := [`ConcreteSpec, `ConcreteSpecEvidence, `Concrete, `ConcreteChecks]

/-- An independent proof checker as CI runs it: the libraries it replays; the job's name (a line
of `required-checks.txt`, or for a job of the kernel audit one its aggregate needs, `audit`) and key in
the workflow; the job's `if:` value (`none`: the job has none
and runs on every trigger); when that makes it run, in full and short; its `runs-on:` value; the
exact step running it, as the workflow writes it (YAML, compared as read); and the script lines
that step's command runs. -/
structure Checker where
  name : String
  tool : String
  libraries : List Name
  job : String
  key : String
  condition : Option String
  when : String
  whenShort : String
  runner : String
  step : String
  anchors : List Anchor
  audit : Bool

/-- The workflow a checker's job is in. -/
def Checker.workflow (c : Checker) : String := if c.audit then auditWorkflow else TrustReport.workflow

/-- The text of a step written one line per element. -/
def stepText (lines : List String) : String := "\n".intercalate lines

def everyTrigger : String := "every landing (pull requests, merge queue), main pushes and manual dispatch"

def auditWhen : String := "every night on main, every release tag (`v*`) and manual dispatch; on no pull " ++
  "request, merge group or push to main: a release needs its success, and it gates no landing"
def auditWhenShort : String := "nightly, every release"

def externalStep (name target : String) : String := stepText
  [s!"      - name: {name}", "        env:", r#"          LEAN_NUM_THREADS: '4'"#,
   r#"        shell: "nix develop .#extcheck --command bash --noprofile --norc -eo pipefail {0}""#,
   s!"        run: bash scripts/proofs/external.sh {target}"]

def checkers : List Checker := [
  ⟨"leanchecker (replays in Lean's kernel)", "leanchecker", [`ConcreteSpec, `ConcreteSpecEvidence],
    "Kernel replay (leanchecker)", "kernel-replay", none, everyTrigger, "every landing", linuxRunner,
    stepText ["      - name: Kernel replay (leanchecker) (scripts/proofs/kernel_replay.sh)",
      "        run: bash scripts/proofs/kernel_replay.sh"],
    [⟨"scripts/proofs/kernel_replay.sh", "leancheck \"$SPATH\" --fresh ConcreteSpecEvidence > \"$TMP/f.out\" 2>&1; rc=$?"⟩,
     ⟨"scripts/proofs/kernel_replay.sh", "leancheck \"$SPATH\" --verbose ConcreteSpec ConcreteSpecEvidence > \"$TMP/m.out\" 2>&1; rc=$?"⟩], false⟩,
  ⟨"con-leche and nanoda (independent kernels)", "con-leche and nanoda", [`ConcreteSpec, `ConcreteSpecEvidence],
    "External re-check (spec and evidence)", "external-recheck-spec", none, auditWhen, auditWhenShort,
    "ubuntu-latest",
    externalStep "Re-check spec and evidence (con-leche, nanoda)" "spec",
    [⟨"scripts/proofs/external.sh", "target=${1:-both}"⟩,
     ⟨"scripts/proofs/external.sh", "if [ \"$target\" != compiler ]; then\n  PROOF_PKG=SpecAndEvidence PROOF_ROOT_ENV=1 " ++
       "check_export ConcreteSpecEvidence spec s12:ConcreteSpec ConcreteSpec ConcreteSpecEvidence\nfi"⟩], true⟩,
  ⟨"con-leche and nanoda (independent kernels)", "con-leche and nanoda", [`Concrete],
    "External re-check (compiler)", "external-recheck-compiler",
    none, auditWhen, auditWhenShort, "ubuntu-latest",
    externalStep "Re-check compiler proofs (con-leche, nanoda)" "compiler",
    [⟨"scripts/proofs/external.sh", "target=${1:-both}"⟩,
     ⟨"scripts/proofs/external.sh", "if [ \"$target\" != spec ]; then\n  PROOF_PKG=Concrete PROOF_ROOT_ENV=1 " ++
       "check_export Concrete compiler s8:Concrete\nfi"⟩], true⟩
]

/-- The re-check of slice 0's final roots (R-0762) in a workflow of its own: the module it
re-checks (its `.olean` import closure and its export), the checkers it runs; the workflow, the
job's key and name (`${{ matrix.arch }}` standing for each architecture), its `strategy:` and
`defaults:` values and its step (YAML, compared as read; the architectures are the matrix's `arch`
values), its runner; when it runs, in full and short; when a checker's verdict counts; and the
lines of the runner script starting each checker. The job is in no required check, so it gates no
landing (`rootRecheckCheck`). -/
structure RootRecheck where
  module : Name
  tools : List String
  counts : String
  workflow : String
  key : String
  job : String
  strategy : String
  defaults : String
  runner : String
  step : String
  when : String
  whenShort : String
  anchors : List Anchor

/-- The keys the final roots' job may have: the matrix (`strategy`) and the shell (`defaults`) are
compared as stated, and any other key (`if`, `continue-on-error`, `env`, ...) is refused. -/
def rootJobKeys : List String := ["name", "runs-on", "timeout-minutes", "strategy", "defaults", "steps"]

def rootRecheck : RootRecheck :=
  { module := `Concrete.FinalRoots
    tools := ["leanchecker", "lean4lean", "con-leche", "nanoda", "comparator", "kefir", "nano-lean", "Tenet"]
    counts := "a checker's acceptance counts only when, in the same run, it gives no wrong verdict " ++
      "on the Lean Kernel Arena's CI set rebuilt at Lean v4.35.0 (`vendor/lean-kernel-arena`, " ++
      "`nix/arena.nix`: no rejection of a test prescribed accept, no acceptance of one prescribed " ++
      "reject; declines, axiom-policy refusals, time-outs and exhausted resources are incomplete) and gives at least one " ++
      "correct acceptance and rejection there; the job fails while a qualified checker rejects " ++
      "the roots, a checker of the original five that the arena does not disqualify has no " ++
      "counted acceptance, or a control (a corrupted proof, a weakened statement, a nonstandard " ++
      "axiom) has no counted refusal"
    workflow := ".github/workflows/final-roots.yml"
    key := "final-roots"
    job := "Final roots, eight checkers (${{ matrix.arch }})"
    strategy := stepText ["fail-fast: false", "matrix:", "  include:", "    - arch: x86-64",
      "      runner: ubuntu-24.04", "    - arch: aarch64", "      runner: ubuntu-24.04-arm"]
    defaults := stepText ["run:", "  shell: bash"]
    runner := "${{ matrix.runner }}"
    step := stepText [
      "      - name: Eight checkers on the final roots, qualified on the arena's tests, with negative controls (scripts/proofs/final_roots.lean)",
      "        run: |",
      "          nix develop .#rootcheck --command env LEAN_NUM_THREADS=4 \\",
      "            lake env lean --run scripts/proofs/final_roots.lean \"$RUNNER_TEMP/final-roots.tsv\""]
    when := "main pushes, pull requests changing the files its path filter lists, and manual dispatch; " ++
      "in no required check, so it gates no landing"
    whenShort := "main pushes, matching PRs; gates no landing"
    anchors := [
      ⟨"scripts/proofs/final_roots.lean", "timed tmp \"leanchecker\" #[\"--fresh\", \"Concrete.FinalRoots\"] childEnv"⟩,
      ⟨"scripts/proofs/final_roots.lean", "timed tmp (lean4lean ++ \"/bin/lean4lean\") #[\"--fresh\", \"Concrete.FinalRoots\"] childEnv"⟩,
      ⟨"scripts/proofs/final_roots.lean", "timed tmp (conleche ++ \"/bin/con-leche\") #[\"--verified\", \"--jobs=1\", stream.toString]"⟩,
      ⟨"scripts/proofs/final_roots.lean", "timed tmp (nanoda ++ \"/bin/nanoda_bin\") #[cfg.toString]"⟩,
      ⟨"scripts/proofs/final_roots.lean", "timed tmp \"lake\" (#[\"comparator\", s!\"--config={cfg}\", s!\"--challenge-from-export={ch.stream}\"] ++"⟩,
      ⟨"scripts/proofs/final_roots.lean", "timed tmp (kefir ++ \"/bin/kefir\")"⟩,
      ⟨"scripts/proofs/final_roots.lean", "timed tmp (nanolean ++ \"/bin/nl-fast\") (#[\"--config\", nlConfig.toString, \"--no-cache\", \"-j\", \"4\"] ++"⟩,
      ⟨"scripts/proofs/final_roots.lean", "timed tmp (tenet ++ \"/bin/tenet\") #[\"check\", stream.toString, \"--jobs\", \"4\"]"⟩] }

/-- The architectures of a stated matrix: its `include` items' `arch` values, in order. -/
def matrixArches (strategy : String) : List String :=
  match Yaml.parse strategy with
  | .ok n => match (n.get? "matrix").bind (·.get? "include") with
    | some (.seq items) => items.filterMap fun i => match i.get? "arch" with
      | some (.scalar a) => some a
      | _ => none
    | _ => []
  | .error _ => []

/-- Something trusted that neither the premise catalog nor `checkers` states: a short and a full
description, the row that owns it and its anchors. -/
structure Trusted where
  what : String
  short : Premises.Prose
  plain : Premises.Prose
  owner : String
  anchors : List Anchor

def trustedOutside : List Trusted := [
  ⟨"Toolchains and Nix seed", "prebuilt Lean, nixpkgs' LLVM, musl, macOS SDK, bootstrap seed",
    "Lean is the prebuilt v4.35.0 release archive (fetched by `flake.nix`, installed by elan in CI); the LLVM " ++
    "tools, musl and, on aarch64-darwin, the macOS SDK (`apple-sdk_15`) the native build uses come from the " ++
    "pinned nixpkgs, possibly from its binary cache; that nixpkgs' bootstrap tools seed every Nix build; nothing " ++
    "is rebuilt from source yet", "R-0761",
    [⟨"flake.nix", "url = \"https://github.com/leanprover/lean4/releases/download/v4.35.0/"⟩,
     ⟨"nix/native-policy.nix", "llvm = pkgs.llvmPackages_21;"⟩,
     ⟨"nix/native-policy.nix", "musl = pkgs.pkgsStatic.musl;"⟩,
     ⟨"nix/native-policy.nix", "sdk = pkgs.apple-sdk_15;"⟩,
     ⟨workflow, "uses: leanprover/lean-action@v1"⟩]⟩
]

/-- Where a test runs. -/
inductive Runs where
  /-- In the named jobs of every landing (lines of `required-checks.txt`). -/
  | landing (jobs : List String)
  /-- On demand only, through the named workflow or entry file. -/
  | onDemand (path : String)
  /-- Not on main yet. -/
  | notBuilt

/-- What the gate measures from the Lean environment and the checkout besides the claims. -/
structure Inputs where
  leanToolchain : String
  nixpkgsRev : String
  /-- `ConcreteChecks.IndependentSpec.Compare.buildCorpus.length`. -/
  corpusFiles : Nat
  /-- `ConcreteChecks.IndependentSpec.Agreement.fragment.length`. -/
  fragmentFiles : Nat
  /-- Each checker's job key, and the final roots' (`RootRecheck.key`), with the fingerprint of the
  job as read (`jobFingerprint`). -/
  jobs : List (String × String) := []

/-- A `#guard` a test reports: the file holding it and the term it checks, elaborated. The gate
finds it live in the file (`liveGuards`); its fingerprint is the cone of the term's constants. -/
structure Guard where
  path : String
  term : Expr

/-- Test evidence: never counted as proof. `anchors` pin its recorded result or its scope;
`guards` are the live checks it reports; `definitions` are printed in full in the appendix, with
their fingerprints. -/
structure Test where
  row : String
  short : Premises.Prose
  plain : Inputs → Premises.Prose
  runs : Runs
  anchors : List Anchor
  guards : List Guard
  definitions : List Name

/-- The definition the R-0758 equality would be, and the tested weaker statement. -/
def equality : Name := `ConcreteChecks.IndependentSpec.Compare.Equivalent
def acceptedEquality : Name := `ConcreteChecks.IndependentSpec.Compare.AcceptedEquivalent

def tests : List Test := [
  ⟨"rows", "every row of `tests/manifest.tsv`",
    fun _ => "every row of `tests/manifest.tsv` gets its expected outcome: a `bir:` or `con:` row expecting " ++
    "an exit or a trap is built and run; a refusal row's diagnostic is checked without a run; a backend-limit " ++
    "row (expectation `llvm ...`) builds and runs the LLVM executable and checks the LCB refusal; a `cli:` row " ++
    "checks the CLI's diagnostic",
    .landing ["Tests (x86-64, rows)", "Tests (aarch64-macos, rows)"],
    [⟨"scripts/checks/compiler/tests.sh", "case \"$expect\" in \"exit \"*|\"trap \"*) form=runs ;; *) form=emit-only ;; esac"⟩,
     ⟨"scripts/checks/compiler/tests.sh", "\"llvm \"*) check_backend_limit \"$program\" \"$d\" \"$expect\" ;;"⟩,
     ⟨"scripts/checks/compiler/tests.sh", "check_cli_case \"$name\" \"$program\" \"$d\" \"$expect\""⟩,
     ⟨"tests/manifest.tsv", "# Programs are bir:NAME, con:tests/PATH.con, or a known cli: case."⟩], [], []⟩,
  ⟨"R-0756", "enumerated programs up to a size bound, against the specification",
    fun _ => "slice-0 programs up to a bound, on both backends and routes, against the specification: every " ++
    "program of the slice-0 grammar with at most N tokens whose names and literals are the representatives of " ++
    "`Exhaustive.Grammar.slice0Alphabet` (`--tokens N`; `Exhaustive.Grammar.enumeration_correct`), or four " ++
    "hand-chosen families (`--atoms N`); at 14 tokens every landing; larger bounds nightly and on demand in " ++
    "`.github/workflows/slice0-exhaustive.yml`, with no run result recorded here",
    .landing ["Slice 0 exhaustive (x86-64, 14 tokens)"],
    [⟨".github/workflows/lean_action_ci.yml", "--shard 0/1 --tokens 14 --jobs 4"⟩,
     ⟨".github/workflows/slice0-exhaustive.yml", "  schedule:\n"⟩], [],
    []⟩,
  ⟨"R-0757", "41 compiler mutants, round 13; no survivor",
    fun _ => "41 compiler mutants (`docs/slice0/WRONG_COMPILER.md`), all measured in round 13 at `47173760` on " ++
    "x86-64 Linux: 22 stopped by the theorem build; 1 by the seal (the theorem build also fails). The rest are " ++
    "stopped by no theorem there: 6 make the compiler refuse valid programs and are stopped by fixtures, 5 of them by " ++
    "rows too (with R-0759's later theorems the theorem build stops all 6, rerun at `595ccc865`); 3 by the seal, fixtures and rows; 7 by registered rows or their checks only, among them the three " ++
    "wrong LLVM outputs V1, V2 and V6; 2 not stopped, which change no output of a slice-0 build; no survivor",
    .onDemand "scripts/checks/compiler/wrong_compiler.lean",
    [⟨"docs/slice0/WRONG_COMPILER.md", "Summary of the 41 mutants in round 13"⟩,
     ⟨"docs/slice0/WRONG_COMPILER.md", "| theorem build fails | 22 |"⟩,
     ⟨"docs/slice0/WRONG_COMPILER.md", "| seal; the theorem build also fails | 1 |"⟩,
     ⟨"docs/slice0/WRONG_COMPILER.md", "| refuses a valid program; stopped by fixtures and rows, no theorem | 5 | F5, L2, S1, S2 "⟩,
     ⟨"docs/slice0/WRONG_COMPILER.md", "| refuses a valid program; stopped by a fixture module only, no theorem | 1 | R2"⟩,
     ⟨"docs/slice0/WRONG_COMPILER.md", "| miscompiles; stopped by seal, fixtures and rows, no theorem | 3 | N2, N5, N7 |\n| stopped by rows or their checks only, no theorem | 7 | V1, V2, V6 "⟩,
     ⟨"docs/slice0/WRONG_COMPILER.md", "| not stopped, changes no output and no claim | 2 | V4, E2 |"⟩,
     ⟨"docs/slice0/WRONG_COMPILER.md", "The six mutants that refuse valid programs, rerun at commit `595ccc865`"⟩,
     ⟨"docs/slice0/WRONG_COMPILER.md", "| **survivors** (every check passes, a witness changes) | 0 | - |"⟩], [], []⟩,
  ⟨"R-0758", "the semantics equality is not proved; its accepted-file part is tested",
    fun i => s!"`{equality}` is not proved: the corpus check finds disagreements, each explained by " ++
    s!"findings F1-F6. The weaker `{acceptedEquality}` (same accepted files, exits and trap sites) is checked by " ++
    s!"`#guard`, both routes, on the {i.corpusFiles} entries of `buildCorpus`; the kernel proves whole-file " ++
    s!"agreement only on the {i.fragmentFiles} files of `fragment` (A, `fragment_agrees`). The guard and both definitions follow",
    .landing ["Lean build"],
    [], [⟨"ConcreteChecks/IndependentSpec/Compare.lean",
      mkApp (mkConst ``ConcreteChecks.IndependentSpec.Compare.acceptedAgree)
        (mkConst ``ConcreteChecks.IndependentSpec.Compare.buildCorpus)⟩],
    [equality, acceptedEquality]⟩,
  ⟨"R-0760", "seeded, bounded byte fuzzing of the native front end against the Lean one",
    fun _ => "a seeded, bounded campaign (`scripts/checks/compiler/frontend_fuzz.lean`, seed 20261211, 150 " ++
    "cases by default) mutates the bytes `concrete build` reads (source, `Concrete.toml`, path: malformed UTF-8, " ++
    "a byte-order mark, NUL, random bytes, long inputs, nesting to depth 200,000). The linked `concrete` " ++
    "executable's refusals must equal, as the CLI renders them, the Lean front end's or the source-limit and " ++
    "stack-policy refusals `concrete build` adds, and its images, on accepted " ++
    "inputs within a quota per category, end with the specification's observation; the registered front end " ++
    "is compared with the kernel-evaluable one and with the independent byte-to-verdict reference (differences " ++
    "explained only by recorded findings), and path admission with the specification's path rules. The corpus " ++
    "grows on new front-end or executable-report features, not on instruction coverage; a planted acceptance " ++
    "of overlong UTF-8 is caught; at nesting depth 1,000,000 the executable gives the CLI's source-limit refusal",
    .landing ["Tests (x86-64, gates)", "Tests (aarch64-macos, gates)"],
    [⟨"scripts/checks/compiler/tests.sh",
       "\"$fuzz_dir/.lake/build/bin/frontend-fuzz\" --concrete \"$root/.lake/build/bin/concrete\""⟩,
     ⟨"scripts/checks/compiler/frontend_fuzz.lean", "seed : UInt64 := 20261211"⟩,
     ⟨"scripts/checks/compiler/frontend_fuzz.lean", "cases : Nat := 150"⟩,
     ⟨"scripts/checks/compiler/frontend_fuzz.lean", "def plantedControl"⟩], [], []⟩,
  ⟨"R-0746", "the vendored ISA model against aarch64-linux hardware",
    fun _ => ["the vendored AArch64 model against an aarch64-linux processor, on the instruction subset " ++
    "`", .decl ``Concrete.NativeImage.Arm64Fidelity.inSubset, "` decides (`docs/slice0/isa-conformance.md`): random vectors from fixed " ++
    "seeds and a fresh seed, and the four corpus images, run on the processor and in the model; the gates shards " ++
    "replay the committed recording in the model with the controls. It is evidence on the vectors and images it runs, never a proof"],
    .landing ["ISA conformance (aarch64-linux hardware)", "Tests (x86-64, gates)", "Tests (aarch64-macos, gates)"],
    [⟨workflow, "hardware 1 2 3 4 --count 1000 --fresh 2000 --out isa-conformance-run.txt"⟩,
     ⟨"scripts/checks/compiler/tests.sh", "\"$isa_dir/.lake/build/bin/isa-conformance\" local"⟩], [], []⟩,
  ⟨"R-0761", "toolchains rebuilt from source on two hosts",
    fun _ => "toolchains rebuilt from source, byte-identical on two hosts", .notBuilt, [], [], []⟩
]

/-- What no theorem and no test above covers: a short and a full description, and the issue or
row that owns it. -/
structure Gap where
  short : Premises.Prose
  plain : Premises.Prose
  owner : String

def notCovered : List Gap := [
  ⟨"LLVM images: conditional, not independently checked", "LLVM images: every claim about one is conditional on " ++
    "its named premises, and the image is not independently checked (slice 1). An LCB image has a proved image " ++
    "step only with an image-validated receipt (`NativeImage.Receipt.issue_bytes_image`, aarch64-linux), whose " ++
    "checks are made by code the Lean compiler built, not by the kernel",
    "ISS-0159, R-0754"⟩,
  ⟨"what emitted LLVM modules mean", "what the emitted LLVM modules mean: the LLVM theorems assume the " ++
    "printer contract over an opaque interpretation of the modules' bytes", "R-0755"⟩,
  ⟨"run-time exhaustion", "resource exhaustion at run time: LCB has no exhaustion observation; " ++
    "`[policy] max-stack-bytes` bounds an image's stack demand only on aarch64-linux (elsewhere a manifest that " ++
    "sets it is refused), and no theorem shows that the system provides that stack", "R-0754"⟩,
  ⟨"refusals outside the production run", "that `concrete build` refuses a valid program nowhere outside " ++
    "`Driver.run`, which `Driver.NoOverRefusal.accepted_or_stopped` covers: not the source's token and nesting " ++
    "limits before it, nor the target, assembly, native tool and stack-policy steps around and after it", "R-0759"⟩,
  ⟨"some primary spans", "where a refusal under `LocalsUsed@1`, `Lexed@2`, `EntryName@1`, " ++
    "`FreshLocal@1`, `ExpectedTypeLiteral@1` or `LiteralTyped@1` should point: the " ++
    "theorems state the reported span, and no decision fixes it", "R-0759"⟩,
  ⟨"kernel re-derivation of every build output", "`concrete build` publishes a receipt and a pre-link " ++
    "certificate per backend (`Native.receiptRecords`) and `concrete verify`, the release audit, has the kernel check their replay " ++
    "(`Native.Verify.lcb_check`, `Native.Verify.llvm_check`), but the kernel does not re-derive `lcb_rt.s` or, on " ++
    "Linux, `lcb_body.s` (the reproduction compares them in code the Lean compiler built) and takes the native " ++
    "object, link-input and executable digests from compiled hashing; `lcb.image-receipt` is made by compiled " ++
    "code, records the image as compiler-checked, and is compared by it in `concrete verify` " ++
    "(`Native.Reproduce.checkImageRecords`), where the kernel checks the acceptance of the published `lcb.exe` " ++
    "and `lcb.cert` (`Native.Verify.lcbImage`, `lcbImage_sound`) and does not read the receipt", "ISS-0160, R-0743 7d.4"⟩,
  ⟨"an audit of every accepted program", "that the audit decides every program `concrete build` accepts: the " ++
    "kernel's cost grows faster than the image, and at 32 additions, each bound by its own `let`, it stops at its " ++
    "budget. Such a build stays compiler-checked; an audit that does not decide is incomplete, never a pass", "ISS-0201"⟩
]

/-- An audit finding's standing after the coordinator's confirmation. -/
inductive Standing where
  /-- Confirmed: a defect or an open gap of the stated guarantee. -/
  | confirmed
  /-- Confirmed behavior within a documented scope or premise: hardening, not a broken guarantee. -/
  | hardening
  deriving BEq

def Standing.name : Standing → String
  | .confirmed => "confirmed"
  | .hardening => "confirmed, documented scope"

/-- A finding of an audit, recorded without a fix. -/
structure Finding where
  id : String
  standing : Standing
  plain : Premises.Prose

/-- The audit whose findings `openIssues` records. -/
def audit : String := "2026-12-11 red-team audit (agy), confirmed independently"

def openIssues : List Finding := [
  ⟨"B2", .confirmed, "no theorem binds the published `llvm.exe`, or an `lcb.exe` without an image-validated receipt, " ++
    "to the specification except under named premises"⟩,
  ⟨"B3", .hardening, "receipts are now published (`Native.receiptRecords`); replay `check` requires the production " ++
    "profile (`Certificate.ProductionProfile`: the production `maxBIRSlots`, and the pins' " ++
    "invocations as the profile's tools, one per handoff role) with the project's SSA work limit and image-stack " ++
    "budget (`Certificate.ProjectMatches`), so the first conjunct of `ToolPinsMatch` holds; that " ++
    "each pin resolves to a binary with its digest stays a hypothesis of `Replay.sound` (a native-handoff premise)"⟩,
  ⟨"B4", .hardening, "`native_trace_check.lean` binds the roots to the given source and the files on disk to the " ++
    "inventory, but accepts a tool output replaced together with its digest in both the inventory and the trace"⟩,
  ⟨"B6", .hardening, "`concrete build` refuses sources past 8,192 tokens or delimiter nesting 256 before the parser " ++
    "(`Driver.sourceLimitRefusal`); that the sources within the limits fit an 8 MiB stack is measured, not proved " ++
    "(`Concrete/Driver/SourceLimits.lean`)"⟩,
  ⟨"B8", .hardening, "the development CLI trusts its environment: the dynamic loader's `LD_PRELOAD` applies to it " ++
    "and `CONCRETE_NATIVE_POLICY` chooses the store object whose anchored digest it checks; the installed CLI does not"⟩
]

/-- What an outside reviewer reads first, in order: a path and why. -/
def reviewerPacket : List (String × String) := [
  ("Concrete/Premises/Statements.lean", "statements"),
  ("Concrete/Chain/Compose.lean", "`SourceLCBRefines`"),
  ("Concrete/Interfaces/Behavior.lean", "`BehaviorRefinement`"),
  ("Concrete/PremiseCatalog.lean", "premises"),
  ("Concrete/Driver/Refusals.lean", "refusals"),
  ("Concrete/Driver/Slice0Registration.lean", "chains")
]

/-- Everything the report is generated from that is data. -/
structure Report where
  claims : List Claim
  endTheorem : Name
  premises : List Premises.Premise
  composed : List Premises.ComposedTheorem
  subjects : List Name
  checkers : List Checker
  rootRecheck : RootRecheck
  trusted : List Trusted
  tests : List Test
  notCovered : List Gap
  openIssues : List Finding
  reviewerPacket : List (String × String)

def report : Report :=
  { claims := registeredClaims ++ extraClaims, endTheorem := Premises.endTheorem, premises := Premises.all,
    composed := Premises.composed, subjects, checkers, rootRecheck, trusted := trustedOutside, tests, notCovered,
    openIssues, reviewerPacket }

/-! ## Reading declarations -/

/-- A declaration as the report reads it: its universe parameters, its type, its body (a
definition's), its constructors' names and types (an inductive's) and its docstring. -/
structure Decl where
  levelParams : List Name
  type : Expr
  value : Option Expr
  ctors : List (Name × Expr)
  doc : Option String

/-- The environment's declaration of `n`. -/
def envDecl (n : Name) : MetaM (Option Decl) := do
  let env ← getEnv
  let some info := env.find? n | return none
  let doc ← findDocString? env n
  let (value, ctors) ← match info with
    | .defnInfo d => pure (some d.value, [])
    | .inductInfo i => pure (none, ← i.ctors.mapM fun c => return (c, (← getConstInfo c).type))
    | _ => pure (none, [])
  return some ⟨info.levelParams, info.type, value, ctors, doc⟩

/-- The roots of the modules a fingerprint does not follow: Lean's own toolchain, which the
report pins by its version (`lean-toolchain`). -/
def toolchainRoots : List Name := [`Init, `Std, `Lean, `Lake]

/-- Whether a fingerprint follows `n`, by the module that declares it, not by its name: every
module outside `toolchainRoots` (the project's libraries, the vendored ISA model, the pinned LCB),
so private declarations (`_private.<module>.0.<name>`), instances and auxiliary declarations of a
followed module are followed whatever their names. A declaration of no imported module belongs
to the file being elaborated and is followed. -/
def followed (env : Environment) (n : Name) : Bool :=
  match env.getModuleIdxFor? n with
  | some i => !toolchainRoots.contains (env.header.moduleNames[i.toNat]?.getD .anonymous).getRoot
  | none => true

/-- One declaration of a cone: its own hash and the followed declarations it names. -/
structure Node where
  hash : UInt64
  children : Array Name

/-- The node of `n`: its type, its body unless it is a subject, and its constructors' names and
types. -/
def node (subjects : List Name) (lookup : Name → MetaM (Option Decl)) (n : Name) : MetaM (Option Node) := do
  let some d ← lookup n | return none
  let body := if subjects.contains n then [] else d.value.toList
  let exprs := d.type :: body ++ d.ctors.map (·.2)
  let hash := exprs.foldl (fun h e => mixHash h e.hash) (d.ctors.foldl (fun h c => mixHash h (hash c.1)) (hash n))
  let env ← getEnv
  let children := (exprs.toArray.flatMap (·.getUsedConstants)).filter (followed env)
  return some ⟨hash, children⟩

private def hex (h : UInt64) : String :=
  let digits := Nat.toDigits 16 h.toNat
  String.ofList (List.replicate (16 - digits.length) '0' ++ digits)

/-- The fingerprint of `roots` and `text`: twelve hex digits of a hash of `text` and of every
node of the cone `roots` reach. The cone's hash is a sum of its nodes' hashes, each mixed with its
name, so it does not depend on the order of the walk; a missing root hashes as missing. -/
def fingerprint (nodeOf : Name → MetaM (Option Node)) (roots : List Name) (text : String) :
    MetaM String := do
  let mut seen : Std.HashSet Name := {}
  let mut work : Array Name := roots.toArray
  let mut acc : UInt64 := 0
  while h : work.size > 0 do
    let n := work[work.size - 1]
    work := work.pop
    if seen.contains n then continue
    seen := seen.insert n
    match ← nodeOf n with
    | none => acc := acc + mixHash (hash n) 0x6d697373696e67
    | some nd =>
      acc := acc + mixHash (hash n) nd.hash
      for c in nd.children do
        unless seen.contains c do work := work.push c
  return String.ofList ((hex (mixHash (mixHash acc seen.size.toUInt64) (hash text))).toList.take 12)

/-! ## Rendering a statement -/

/-- `e` printed canonically: full names, no namespace or `open` in scope, at `width`. -/
def canonical (e : Expr) (width : Nat) : MetaM String :=
  withTheReader Core.Context (fun c => { c with currNamespace := .anonymous, openDecls := [] }) <|
    withOptions (fun o => o.setBool `pp.fullNames true) do
      return (← ppExpr e).pretty width

/-- Whether `n` is unfolded at a conclusion. -/
def inLayer (n : Name) : Bool := statementLayer.any (·.isPrefixOf n)

/-- `e` with the statement layer's definitions unfolded at its conclusion: through `∀`, `→`,
`∧`, `∃` and `let`, never inside a hypothesis. Each unfolding spends one unit of `fuel`; running
out fails, so a recursive statement cannot loop. -/
partial def expand (lookup : Name → MetaM (Option Decl)) (fuel : Nat) (e : Expr) : MetaM Expr :=
  forallTelescope e fun xs body => do
    let body := body.headBeta
    let body ← match body with
      | .letE _ _ v b _ => expand lookup fuel (b.instantiate1 v)
      | _ =>
        if body.isAppOfArity ``And 2 then
          pure (mkAnd (← expand lookup fuel body.appFn!.appArg!) (← expand lookup fuel body.appArg!))
        else if body.isAppOfArity ``Exists 2 then
          match body.appArg! with
          | .lam n t b bi =>
            withLocalDecl n bi t fun x => do
              let inner ← expand lookup fuel (b.instantiate1 x)
              pure (mkApp2 body.appFn!.appFn! body.appFn!.appArg! (← mkLambdaFVars #[x] inner))
          | _ => pure body
        else match body.getAppFn with
          | .const c us =>
            if !inLayer c then pure body else
            match ← lookup c with
            | some { value := some v, levelParams, .. } =>
              if fuel == 0 then throwError "trust report: unfolding {c} does not terminate"
              expand lookup (fuel - 1) ((v.instantiateLevelParams levelParams us).beta body.getAppArgs)
            | _ => pure body
          | _ => pure body
    mkForallFVars xs body

/-- How a proposition is named in a list: `=` an equation, `¬` a negation, `∈` a membership, `∃`
an existential, `→` an implication or universal statement, else its head's name. -/
def headName (t : Expr) : String :=
  match t.getAppFn with
  | .const ``Eq _ => "="
  | .const ``Not _ => "¬"
  | .const ``Membership.mem _ => "∈"
  | .const ``Exists _ => "∃"
  | .const n _ => s!"`{n}`"
  | .forallE .. => "→"
  | _ => "a local proposition"

/-- The propositions a statement is conditional on, read from its expansion: `hypotheses`, the
proposition binders of its outer telescope; `conditions`, those inside its conclusion (under a
conjunct or an existential); `carried`, the proposition fields of its arguments' structures. -/
structure Shape where
  hypotheses : List String := []
  conditions : List String := []
  carried : List String := []

private def binderName (x : Expr) : MetaM (Option Name) := do
  let n := (← x.fvarId!.getDecl).userName
  return if n.hasMacroScopes || n.isAnonymous then none else some n

private def named (x : Expr) (s : String) : MetaM String := do
  return match ← binderName x with
    | some n => s!"{n} ({s})"
    | none => s

/-- The shape of an expanded statement; `nested` once inside its conclusion. -/
partial def shape (e : Expr) (nested : Bool) : MetaM Shape :=
  forallTelescope e fun xs body => do
    let mut s : Shape := {}
    for x in xs do
      let t ← inferType x
      if ← isProp t then
        let entry ← named x (headName t)
        s := if nested then { s with conditions := s.conditions ++ [entry] }
          else { s with hypotheses := s.hypotheses ++ [entry] }
      else if let .const S _ := t.getAppFn then
        if isStructure (← getEnv) S then
          for f in getStructureFields (← getEnv) S do
            let projType := (← getConstInfo (S ++ f)).type
            if let some h ← forallTelescope projType fun _ b => do
                return if ← isProp b then some (headName b) else none then
              if let some n ← binderName x then
                s := { s with carried := s.carried ++ [s!"{n}.{f} ({h})"] }
    let inner ← if body.isAppOfArity ``And 2 then
        merge (← shape body.appFn!.appArg! true) (← shape body.appArg! true)
      else if body.isAppOfArity ``Exists 2 then
        match body.appArg! with
        | .lam n t b bi => withLocalDecl n bi t fun x => shape (b.instantiate1 x) true
        | _ => pure {}
      else pure {}
    merge s inner
where
  merge (a b : Shape) : MetaM Shape :=
    return ⟨a.hypotheses ++ b.hypotheses, a.conditions ++ b.conditions, a.carried ++ b.carried⟩

/-- `text`'s lines, each indented by `by_`. -/
def indented (by_ : String) (text : String) : List String :=
  (text.splitOn "\n").map fun l => if l.isEmpty then l else by_ ++ l

/-- The first paragraph of a docstring, its whitespace collapsed. -/
def firstParagraph (doc : String) : String :=
  let para := (doc.splitOn "\n\n").headD ""
  " ".intercalate ((para.split Char.isWhitespace).toList.map (·.toString) |>.filter (· ≠ ""))

/-! ## Measuring -/

/-- A claim as the report shows it. -/
structure Measured where
  claim : Claim
  /-- The root of the module declaring the theorem: its library. -/
  library : Name
  text : String
  /-- The expanded statement, printed canonically. -/
  statement : String
  shape : Shape
  fingerprint : String
  axioms : List Name

/-- A definition the report prints in full. -/
structure Definition where
  name : Name
  text : String
  printed : String
  fingerprint : String

/-- A premise as the appendix shows it: the docstrings of what it locates and of the structure
fields their definitions read. -/
structure MeasuredPremise where
  premise : Premises.Premise
  fingerprint : String
  explained : List (Name × String)

/-- The declarations a premise's catalog entry locates. -/
def locatedDeclarations (p : Premises.Premise) : List Name :=
  p.locations.filterMap (fun | .declaration n => some n | _ => none) ++ p.stageProposition.toList

/-- A reported `#guard` as the appendix shows it: its term printed canonically. -/
structure MeasuredGuard where
  guard : Guard
  printed : String
  fingerprint : String

/-- Everything the report shows that the Lean side determines. -/
structure Snapshot where
  claims : List Measured
  premises : List MeasuredPremise
  definitions : List Definition
  guards : List MeasuredGuard
  inputs : Inputs
  /-- Every docstring the report quotes, complete as Lean returns it, with the declaration it
  documents, in page order: claims' texts, the docstrings premise entries explain and printed
  definitions' texts. The pages print each one's first paragraph (`firstParagraph`); the source
  scan of check 8 reads it whole. -/
  quotedDocstrings : List (Name × String)

/-- How the gate reads Lean: declarations and a theorem's axioms. -/
structure Reader where
  lookup : Name → MetaM (Option Decl)
  axioms : Name → MetaM (List Name)
  /-- The declarations `lookup` answers differently from the environment (`envDecl`). Every other
  answer is the environment's, so a shared cache of the environment's nodes serves it. -/
  changed : List Name := []

/-- The nodes of the environment's declarations (`node subjects envDecl`), shared by the gate runs
of the controls, which differ from the environment in a few declarations at most. -/
abbrev NodeCache := IO.Ref (Std.HashMap Name (Option Node))

def envAxioms (n : Name) : MetaM (List Name) := do
  if (← getEnv).contains n then return ((← collectAxioms n).qsort Name.lt).toList else return []

/-- The structure fields with docstrings that the definition of `n` reads, in order. -/
def fieldsRead (lookup : Name → MetaM (Option Decl)) (n : Name) : MetaM (List Name) := do
  let some { value := some v, .. } ← lookup n | return []
  let env ← getEnv
  (v.getUsedConstants.toList.filter fun c => followed env c && env.isProjectionFn c).eraseDups.filterM fun c =>
    return (← lookup c).any (·.doc.isSome)

def docOf (lookup : Name → MetaM (Option Decl)) (n : Name) : MetaM String := do
  return match ← lookup n with
    | some { doc := some d, .. } => firstParagraph d
    | _ => ""

/-- What the report shows that the Lean side determines, read through `reader`. With `shared`, the
nodes of declarations outside `reader.changed` come from that cache of the environment's nodes
(when `r.subjects` are `subjects`, the cache's), the others are computed through `reader`. -/
def measure (r : Report) (reader : Reader) (inputs : Inputs) (shared : Option NodeCache := none) :
    MetaM Snapshot := do
  let own ← IO.mkRef ({} : Std.HashMap Name (Option Node))
  let nodeOf (n : Name) : MetaM (Option Node) := do
    let (cache, lookup) := match shared with
      | some c => if reader.changed.contains n || r.subjects != subjects then (own, reader.lookup) else (c, envDecl)
      | none => (own, reader.lookup)
    if let some v := (← cache.get)[n]? then return v
    let v ← node r.subjects lookup n
    cache.modify (·.insert n v)
    return v
  let claims ← r.claims.mapM fun c => do
    let decl ← reader.lookup c.theoremName
    let text := firstParagraph ((decl.bind (·.doc)).getD "")
    let (printed, sh) ← match decl with
      | some d => do
        let e ← expand reader.lookup 64 d.type
        pure (← canonical e (pageColumns - 4), ← shape e false)
      | none => pure ("", {})
    let env ← getEnv
    let library := match env.getModuleIdxFor? c.theoremName with
      | some i => (env.header.moduleNames[i.toNat]?.getD .anonymous).getRoot
      | none => .anonymous
    return ⟨c, library, text, printed, sh, ← fingerprint nodeOf (c.theoremName :: c.statement.toList) "",
      ← reader.axioms c.theoremName⟩
  let premises ← r.premises.mapM fun p => do
    let located := locatedDeclarations p
    let fields ← located.flatMapM (fieldsRead reader.lookup)
    let shown := (located ++ fields).eraseDups
    let explained ← shown.mapM fun n => return (n, ← docOf reader.lookup n)
    -- The appendix prints each docstring's first paragraph; the fingerprint hashes them whole.
    let docs ← shown.mapM fun n => return ((← reader.lookup n).bind (·.doc)).getD ""
    return ⟨p, ← fingerprint nodeOf located ("\n".intercalate (p.statement.render :: docs)), explained⟩
  let definitions ← (r.tests.flatMap (·.definitions)).mapM fun n => do
    let printed ← match ← reader.lookup n with
      | some { type, value := some v, .. } => do
        pure (s!"{← canonical type (pageColumns - 4)} :=\n" ++
          "\n".intercalate (indented "  " (← canonical v (pageColumns - 6))))
      | _ => pure "missing"
    return ⟨n, ← docOf reader.lookup n, printed, ← fingerprint nodeOf [n] ""⟩
  let guards ← (r.tests.flatMap (·.guards)).mapM fun g => do
    return ⟨g, ← canonical g.term (pageColumns - 6), ← fingerprint nodeOf g.term.getUsedConstants.toList ""⟩
  let whole (n : Name) : MetaM (Name × String) := return (n, ((← reader.lookup n).bind (·.doc)).getD "")
  let quoted ← (claims.map (·.claim.theoremName) ++ premises.flatMap (·.explained.map (·.1)) ++
    definitions.map (·.name)).mapM whole
  return ⟨claims, premises, definitions, guards, inputs, quoted⟩

/-! ## Rendering -/

/-- Greedy word wrap of `text` to `pageColumns`, the first line after `first`, the others after
`rest`. A word longer than a line stays whole. -/
def wrap (first rest text : String) : List String :=
  let words := (text.splitOn " ").filter (· ≠ "")
  let (lines, current) := words.foldl (init := (([] : List String), first)) fun (lines, current) w =>
    let bare := current == first || current == rest
    let candidate := if bare then current ++ w else current ++ " " ++ w
    if candidate.length ≤ pageColumns || bare then (lines, candidate) else (lines ++ [current], rest ++ w)
  lines ++ [current]

/-- How a premise is named in the appendix; the gate's coverage check looks for exactly this. -/
def premiseEntry (p : Premises.Premise) : String := s!"`{p.id}` ({p.trust.name})"

/-- `text` ending in one full stop. -/
def sentence (text : String) : String := if text.endsWith "." then text else text ++ "."

private def code (n : Name) : String := s!"`{n}`"

private def names (xs : List Name) : String := ", ".intercalate (xs.map toString)

private def list (xs : List String) : String := if xs.isEmpty then "none" else ", ".intercalate xs

private def runsText : Runs → String
  | .landing jobs => s!"every landing, CI {", ".intercalate (jobs.map fun j => s!"\"{j}\"")}"
  | .onDemand path => s!"on demand (`{path}`)"
  | .notBuilt => "not on main yet"

private def runsShort : Runs → String
  | .landing _ => "every landing"
  | .onDemand _ => "on demand"
  | .notBuilt => "not on main yet"

/-- The libraries of claims that no checker replays. -/
def unreplayed (r : Report) (s : Snapshot) : List Name :=
  (s.claims.map (·.library)).eraseDups.filter fun l => !r.checkers.any (·.libraries.contains l)

/-- The axiom set most claims share (the first such in page order), which the report states once. -/
def commonAxioms (s : Snapshot) : List Name :=
  let sets := (s.claims.map (·.axioms)).eraseDups
  let count (a : List Name) := (s.claims.filter (·.axioms == a)).length
  sets.foldl (init := sets.headD []) fun best a => if count a > count best then a else best

/-- The shape of a claim in one sentence. -/
def shapeText (sh : Shape) : String :=
  s!"Hypotheses: {list sh.hypotheses}." ++
  (if sh.conditions.isEmpty then "" else s!" Conditions inside the conclusion: {list sh.conditions.eraseDups}.") ++
  (if sh.carried.isEmpty then "" else s!" Carried by its arguments: {list sh.carried}.")

private def claimHead (m : Measured) : String :=
  match m.claim.statement with
  | some st => s!"{code m.claim.theoremName} : {code st}"
  | none => code m.claim.theoremName

/-- The claim takes the registered LLVM printer premise as a hypothesis. -/
def underPrinter (m : Measured) : Bool :=
  m.shape.hypotheses.any fun h => (h.splitOn s!"`{``Concrete.Premises.P_registered_print}`").length > 1

/-- The rendered report: the summary and the appendix. -/
structure Pages where
  summary : String
  appendix : String

/-- The header of the summary's section on who checks a build. -/
def buildChecksHeader : String := "WHO CHECKS A BUILD (the kernel's replay is a release audit, not part of a build)"

/-- The summary page. -/
def renderSummary (r : Report) (s : Snapshot) : String :=
  let axiomsOf (m : Measured) := if m.axioms.isEmpty then "none" else names m.axioms
  let endClaim := s.claims.find? (·.claim.theoremName == r.endTheorem)
  let rootClaim := (Premises.endRoot r.endTheorem).bind fun n => s.claims.find? (·.claim.theoremName == n)
  let composed := r.composed.find? fun c => some c.theoremName == Premises.endRoot r.endTheorem
  let imageClaim := composed.bind fun c => s.claims.find? (·.claim.theoremName == c.imageTheorem)
  let classes := [Premises.Trust.implementation, .toolchain, .environment].map fun t =>
    s!"{(r.premises.filter (·.trust == t)).length} {t.name}"
  let openIds := (composed.map (·.openBeyond.map Premises.Key.id)).getD []
  let rr := r.rootRecheck
  let checked := r.checkers.map (fun c => s!"{c.tool}: {names c.libraries} ({c.whenShort})") ++
    [s!"{" and ".intercalate (matrixArches rr.strategy)}: {", ".intercalate rr.tools}: {code rr.module} " ++
      s!"({rr.whenShort})"]
  let notReplayed := unreplayed r s
  let others := s.claims.filter fun m => m.claim.theoremName != r.endTheorem &&
    some m.claim.theoremName != rootClaim.map (·.claim.theoremName) &&
    some m.claim.theoremName != imageClaim.map (·.claim.theoremName)
  let short (ms : List Measured) := ", ".intercalate (ms.map (·.claim.theoremName.components.getLast!.toString))
  let byStanding (st : Standing) := (r.openIssues.filter (·.standing == st)).map (·.id)
  let lines :=
    [s!"SLICE 0 TRUST REPORT: summary. Claims, premises, [fingerprint]s in full: TRUST_REPORT_APPENDIX.txt"] ++
    wrap "" "" ("Generated from Lean by `scripts/checks/compiler/trust_report.lean`; do not edit. Lean " ++
      s!"`{s.inputs.leanToolchain}`, nixpkgs `{s.inputs.nixpkgsRev}`.") ++
    (match endClaim with
      | some m => ["", s!"END THEOREM, checked by the Lean kernel (axioms: {axiomsOf m})"] ++
          wrap "" "  " s!"{claimHead m} [{m.fingerprint}]" ++ wrap "  " "  " (sentence m.text) ++
          wrap "  " "  " (shapeText m.shape)
      | none => ["", "END THEOREM: missing"]) ++
    (match rootClaim with
      | some m => wrap "" "  " s!"From the loaded source: {code m.claim.theoremName} [{m.fingerprint}] (composed)."
      | none => ["From the loaded source: missing"]) ++
    (match imageClaim with
      | some m =>
        let axs := if some m.axioms == endClaim.map (·.axioms) then "" else s!" Axioms: {axiomsOf m}."
        wrap "" "  " (s!"To the image: {code m.claim.theoremName} [{m.fingerprint}]. " ++ shapeText m.shape ++ axs)
      | none => []) ++
    wrap "" "  " (s!"Proved ({s.claims.length}, appendix A): {short (others.filter (!underPrinter ·))}; " ++
      s!"given the printer: {short (others.filter underPrinter)}.") ++
    ["", buildChecksHeader] ++ Premises.buildCheckLines.flatMap (fun l => wrap "- " "  " (sentence l)) ++
    ["", "TRUSTED BASE (appendix B to D)"] ++
    wrap "- " "  " (s!"The Lean kernel. Independent re-checks, {checkerArch}: " ++
      "; ".intercalate checked ++
      (if notReplayed.isEmpty then "" else s!"; nothing re-checks {names notReplayed}") ++ ".") ++
    wrap "- " "  " (s!"{r.premises.length} catalog premises ({", ".intercalate classes}); {openIds.length} open " ++
      s!"from the end theorem to a running LCB image (`Concrete.Premises.composed`): {list openIds}.") ++
    r.trusted.flatMap (fun t => wrap s!"- {t.what}: " "  " s!"{t.short.render} ({t.owner}).") ++
    ["", "TESTED ONLY (tests, never proofs; appendix E)"] ++
    r.tests.flatMap (fun t => wrap s!"- {t.row}: " "  " s!"{t.short.render}; {runsShort t.runs}.") ++
    ["", "NEITHER PROVED NOR TESTED (appendix F)"] ++
    wrap "" "" ("; ".intercalate (r.notCovered.map fun g => s!"{g.short.render} ({g.owner})") ++ ".") ++
    ["", "KNOWN OPEN ISSUES, recorded, not fixed (appendix G)"] ++
    wrap "" "" (s!"{", ".intercalate (byStanding .confirmed)} confirmed; " ++
      s!"{", ".intercalate (byStanding .hardening)} confirmed within a documented scope.") ++
    [""] ++ wrap "" "" ("READ FIRST: the appendix, then " ++
      ", ".intercalate (r.reviewerPacket.map fun (path, _) => s!"`{path}`") ++ ".")
  "\n".intercalate lines ++ "\n"

/-- The appendix. -/
def renderAppendix (r : Report) (s : Snapshot) : String :=
  let common := commonAxioms s
  let proved := s.claims.flatMap fun m =>
    let axs := if m.axioms == common then [] else
      [s!"  Axioms: {if m.axioms.isEmpty then "none" else names m.axioms}."]
    [""] ++ wrap "- " "  " s!"{claimHead m} [{m.fingerprint}] (library {m.library})" ++
      wrap "  " "  " (sentence m.text) ++ wrap "  " "  " (shapeText m.shape) ++ axs ++
      ["  Statement:"] ++ indented "    " m.statement
  let assumed := s.premises.flatMap fun mp =>
    let p := mp.premise
    [""] ++ wrap "- " "  " s!"{premiseEntry p} [{mp.fingerprint}], {Premises.assumed}" ++
      wrap "  " "  " (sentence p.statement.render) ++
      wrap "  " "  " s!"Locates: {list (p.locations.map (·.render))}." ++
      mp.explained.flatMap fun (n, doc) =>
        wrap "  " "    " s!"{code n}: {if doc.isEmpty then "(no docstring)" else sentence doc}"
  let checked := r.checkers.flatMap fun c =>
    let others := libraries.filter (!c.libraries.contains ·)
    let job := (s.inputs.jobs.lookup c.key).getD "missing"
    wrap "- " "  " (s!"{c.name}: replays {names c.libraries}, not {names others}; CI job \"{c.job}\" " ++
      s!"(`{c.key}`, job [{job}]){if c.audit then s!" of `{c.workflow}`" else ""}, {c.when}, {checkerArch} Linux. Its step:") ++ indented "  " c.step ++
      wrap "  " "  " s!"which runs, in {", ".intercalate (c.anchors.map (·.path)).eraseDups}: {"; ".intercalate (c.anchors.map fun a => s!"`{(a.text.splitOn "\n").map (·.trimAscii.toString) |> " ".intercalate}`")}."
  let rr := r.rootRecheck
  let rootJob := (s.inputs.jobs.lookup rr.key).getD "missing"
  let rootChecked :=
    wrap "- " "  " (s!"The final roots ({", ".intercalate rr.tools}): re-check {code rr.module}, the published " ++
      s!"statements' roots (R-0762), not the libraries; {rr.counts}; CI job \"{rr.job}\" (`{rr.key}`, job [{rootJob}]) of " ++
      s!"`{rr.workflow}`, on {" and ".intercalate (matrixArches rr.strategy)} Linux: {rr.when}. Its step:") ++
      indented "  " rr.step ++
      wrap "  " "  " s!"which runs, in {", ".intercalate (rr.anchors.map (·.path)).eraseDups}: {"; ".intercalate (rr.anchors.map fun a => s!"`{a.text}`")}."
  let notReplayed := unreplayed r s
  let defs (ns : List Name) := (s.definitions.filter (ns.contains ·.name)).flatMap fun d =>
    wrap "  " "  " s!"{code d.name} [{d.fingerprint}]: {sentence d.text}" ++ indented "    " d.printed
  let guards (gs : List Guard) := (s.guards.filter fun m => gs.any (·.term == m.guard.term)).flatMap fun m =>
    wrap "  " "  " s!"Live in `{m.guard.path}` [{m.fingerprint}]:" ++ indented "    " s!"#guard {m.printed}"
  let lines :=
    ["SLICE 0 TRUST REPORT: appendix to TRUST_REPORT.txt, every claim and premise in full"] ++
    wrap "" "" ("Generated from Lean by `scripts/checks/compiler/trust_report.lean` " ++
      "(`ConcreteChecks/TrustReport.lean`) with the summary and gated with it; do not edit.") ++
    wrap "" "" ("[fingerprint]: twelve hex digits of a hash over every declaration the item's statement " ++
      s!"reaches outside Lean's own toolchain ({names toolchainRoots}), private ones included (types, " ++
      s!"definition bodies, constructors), but the bodies of the compiler under proof ({names r.subjects}); a " ++
      "change of meaning there makes these files stale. A CI job's [fingerprint] hashes the job as read " ++
      "from the workflow with its YAML aliases replaced by what they name.") ++
    ["", "A. PROVED, checked by the Lean kernel"] ++
    wrap "" "" ("Text: the theorem's docstring. Statement: its type, the definitions of " ++
      s!"{names statementLayer} unfolded at its conclusion, printed with full names. Hypotheses: its " ++
      "proposition binders (`=` an equation), named. Every theorem below depends on exactly these axioms " ++
      s!"unless its entry says otherwise: {if common.isEmpty then "none" else names common}.") ++
    proved ++
    ["", "B. ASSUMED: the premise catalog `Concrete/PremiseCatalog.lean`"] ++
    wrap "" "" (s!"Each premise: id (trust class), {Premises.assumed}, its statement verbatim, what it locates, " ++
      "and the docstrings of those declarations and of the structure fields their definitions read.") ++
    assumed ++
    ["", "C. RE-CHECKED by independent proof checkers (libraries replayed, libraries not)"] ++ checked ++
      rootChecked ++
    (if notReplayed.isEmpty then [] else
      wrap "- " "  " s!"No independent checker replays the claims of {names notReplayed}: only the build's own kernel checks them.") ++
    ["", "D. TRUSTED outside the catalog"] ++
    r.trusted.flatMap (fun t => wrap s!"- {t.what}: " "  " s!"{t.plain.render} ({t.owner}).") ++
    ["", "E. TESTED only (tests, never proofs)"] ++
    r.tests.flatMap (fun t => wrap s!"- {t.row}: " "  " s!"{(t.plain s.inputs).render}; {runsText t.runs}." ++
      guards t.guards ++ defs t.definitions) ++
    ["", "F. NEITHER PROVED NOR TESTED above"] ++
    r.notCovered.flatMap (fun g => wrap "- " "  " s!"{g.plain.render} ({g.owner}).") ++
    [""] ++ wrap "" "" s!"G. KNOWN OPEN ISSUES: the {audit}; recorded, not fixed" ++
    r.openIssues.flatMap (fun f => wrap s!"- {f.id} ({f.standing.name}): " "  " s!"{f.plain.render}.") ++
    ["", "H. FOR AN OUTSIDE REVIEWER, read first"] ++
    wrap "" "" ("The summary, this appendix, then " ++ "; ".intercalate
      (r.reviewerPacket.zipIdx.map fun ((path, why), n) => s!"({n + 1}) `{path}`: {why}") ++ ".")
  "\n".intercalate lines ++ "\n"

def render (r : Report) (s : Snapshot) : Pages := ⟨renderSummary r s, renderAppendix r s⟩

/-! ## The gate -/

/-- What the gate reads from the checkout: a file's text, or `none` when it is absent. -/
abbrev Checkout := String → IO (Option String)

def realCheckout : Checkout := fun path => do
  if ← System.FilePath.pathExists path then return some (← IO.FS.readFile path) else return none

/-- One run of the gate: the report's data, how Lean is read, how the report is rendered, and the
checkout. -/
structure Gate where
  report : Report
  reader : Reader
  render : Report → Snapshot → Pages
  checkout : Checkout
  /-- A cache of the environment's nodes shared across runs (`measure`). -/
  nodes : Option NodeCache := none

def Gate.real : Gate :=
  { report := ConcreteChecks.TrustReport.report, reader := { lookup := envDecl, axioms := envAxioms },
    render := ConcreteChecks.TrustReport.render, checkout := realCheckout }

/-- The first key that occurs twice in one object of the JSON text `s`, if any. `s` must already
parse; each key is compared decoded, so two spellings of one key are one key. -/
def duplicateKey (s : String) : Except String (Option String) := do
  -- Each open container: whether it is an object, its keys, and whether a key comes next.
  let mut stack : List (Bool × List String × Bool) := []
  let mut i := s.startPos
  while h : i ≠ s.endPos do
    let c := i.get h
    if c == '"' then
      let mut j := i.next h
      let mut raw := ""
      let mut escaped := false
      while hj : j ≠ s.endPos do
        let d := j.get hj
        j := j.next hj
        if escaped then
          raw := raw.push d
          escaped := false
        else if d == '\\' then
          raw := raw.push d
          escaped := true
        else if d == '"' then break
        else raw := raw.push d
      match stack with
      | (true, keys, true) :: rest =>
        let key ← (Json.parse ("\"" ++ raw ++ "\"")).bind (·.getStr?)
        if keys.contains key then return some key
        stack := (true, key :: keys, false) :: rest
      | _ => pure ()
      i := j
    else
      match c, stack with
      | '{', _ => stack := (true, [], true) :: stack
      | '[', _ => stack := (false, [], false) :: stack
      | '}', _ :: rest | ']', _ :: rest => stack := rest
      | ',', (true, keys, _) :: rest => stack := (true, keys, true) :: rest
      | _, _ => pure ()
      i := i.next h
  return none

private def nixpkgsRev (lock : String) : Except String String := do
  let json ← Json.parse lock
  if let some key ← duplicateKey lock then throw s!"duplicate key {repr key}"
  let locked ← (← (← json.getObjVal? "nodes").getObjVal? "nixpkgs").getObjVal? "locked"
  locked.getObjValAs? String "rev"

/-- Check 5 for one claim: a theorem, proving its statement when one is registered. A statement
with parameters (a discharged premise's proposition) is closed over them, so the theorem must
prove it at every argument. -/
def theoremCheck (c : Claim) : MetaM (List String) := do
  match (← getEnv).find? c.theoremName with
  | some (.thmInfo info) =>
    match c.statement with
    | none => return []
    | some s =>
      unless (← getEnv).contains s do return [s!"{s} is not in the environment"]
      let stmt ← mkConstWithLevelParams s
      let expected ← forallTelescope (← inferType stmt) fun xs _ => mkForallFVars xs (mkAppN stmt xs)
      return if ← isDefEq info.type expected then [] else
        [s!"{c.theoremName} does not prove its registered statement {s}"]
  | some _ => return [s!"{c.theoremName} is not a theorem"]
  | none => return [s!"{c.theoremName} is not in the environment"]

/-- The commands whose effect on the scope (namespace, `open`, `variable`, options) `liveGuards`
replays. -/
def scopeKinds : List SyntaxNodeKind :=
  [``Parser.Command.namespace, ``Parser.Command.section, ``Parser.Command.end, ``Parser.Command.open,
   ``Parser.Command.variable, ``Parser.Command.universe, ``Parser.Command.set_option]

/-- The commands `liveGuards` reads past without replaying: declarations and module docs. A
declaration with a `local` or `scoped` attribute is refused, since it could change how a later
command elaborates in that file alone. Any other command (`#exit` ends the file) is refused. -/
def passedKinds : List SyntaxNodeKind := [``Parser.Command.declaration, ``Parser.Command.moduleDoc]

/-- The terms of the `#guard` commands of the file `path` (text `text`) that run when it builds,
each elaborated as `#guard` elaborates it (`Lean.Elab.Tactic.GuardExpr.evalGuardCmd`), in the
scope it has there: the file is parsed with Lean's parser up to its end or `#exit`; scope commands
are replayed and each `#guard` term is elaborated, with the file's module as the main module (so its
private names resolve). A comment is not a command, so a commented-out guard is not found. Fails
when the file does not parse, has a command outside `scopeKinds`, `passedKinds` and `#guard`, or
when `#guard` has an elaborator or macro besides Lean's. -/
def liveGuards (path text : String) : TermElabM (Except String (List Expr)) := withoutModifyingEnv do
  let env ← getEnv
  let guardKind := ``Parser.Command.guardCmd
  unless (macroAttribute.getEntries env guardKind).isEmpty &&
      (commandElabAttribute.getEntries env guardKind).all (·.declName == ``Lean.Elab.Tactic.GuardExpr.evalGuardCmd) do
    return .error "`#guard` has an elaborator or macro besides Lean's"
  let module := (path.dropSuffix ".lean").toString.splitOn "/" |>.foldl Name.str .anonymous
  setEnv (env.setMainModule module)
  try
    let terms ← liftM <| liftCommandElabM do
      let ictx := Parser.mkInputContext text path
      let (_, ps0, msgs0) ← Parser.parseHeader ictx
      let mut ps := ps0
      let mut msgs := msgs0
      let mut out : Array Expr := #[]
      repeat
        let scope ← getScope
        let env ← getEnv
        let pmctx : Parser.ParserModuleContext :=
          { env, options := scope.opts, currNamespace := scope.currNamespace, openDecls := scope.openDecls }
        let (cmd, ps', msgs') := Parser.parseCommand ictx pmctx ps msgs
        ps := ps'
        msgs := msgs'
        if msgs.hasErrors then throwError "it does not parse"
        if Parser.isTerminalCommand cmd then break
        let line := (ictx.fileMap.toPosition (cmd.getPos?.getD 0)).line
        let k := cmd.getKind
        if scopeKinds.contains k then elabCommand cmd
        else if k == guardKind then
          let e ← liftTermElabM <| Term.withoutErrToSorry do
            try
              let e ← Term.elabTermEnsuringType cmd[1] (mkConst ``Bool)
              Term.synthesizeSyntheticMVarsNoPostponing
              return some (← instantiateMVars e)
            catch _ => return none
          if let some e := e then out := out.push e
        else if passedKinds.contains k then
          let scopedAttr := cmd.find? fun s => s.isOfKind ``Parser.Term.attrKind && s[0].getNumArgs > 0
          if scopedAttr.isSome then throwError "a local or scoped attribute (line {line}) is refused"
        else throwError "the command {k} (line {line}) is not one the check reads"
      return out.toList
    return .ok terms
  catch e => return .error (← e.toMessageData.toString)

/-- The fingerprint of a job as read: twelve hex digits of a hash of its canonical text. -/
def jobFingerprint (job : Yaml.Node) : String := String.ofList ((hex (hash job.render)).toList.take 12)

/-- Check 6 for the triggers of the workflow at `path`: its `on:` value is `triggers`, as read. -/
def triggersCheck (path triggers : String) (wf : Yaml.Node) : List String :=
  match Yaml.parse triggers with
  | .error e => [s!"the report's workflow triggers do not read as YAML: {e}"]
  | .ok expected =>
    if wf.get? "on" == some expected then [] else [s!"the triggers of {path} are not the ones the report states"]

/-- Check 6 for a checker of the kernel audit: its job is no required check of a landing, and the
audit's aggregate (`auditAggregate`) needs it, so a release cannot pass without it. -/
def auditCheck (wf : Yaml.Node) (required : List String) (c : Checker) : List String :=
  let at_ (msg : String) := s!"CI job {repr c.job}: {msg}"
  let needs := ((wf.get? "jobs").bind (·.get? auditAggregate)).bind (·.get? "needs")
  (if required.contains c.job then [at_ "it is a required check; the report states it gates no landing"] else []) ++
    match needs with
    | some (.seq jobs) => if jobs.contains (.scalar c.key) then [] else [at_ s!"{auditAggregate} does not need it"]
    | _ => [at_ s!"{auditWorkflow} has no job {auditAggregate} needing the audit's jobs"]

/-- A job runs `stated` (one step, YAML) exactly: one step equals it as a mapping and no other step
has its name. -/
def stepCheck (at_ : String → String) (stated : String) (job : Yaml.Node) : List String :=
  match Yaml.parse stated, job.get? "steps" with
  | .ok (.seq [step]), some (.seq steps) =>
    let named := steps.filter fun s => s.get? "name" == step.get? "name"
    match (steps.filter (· == step)).length, named.length with
    | 1, 1 => []
    | 0, 0 => [at_ "its step running the re-check does not occur exactly"]
    | 0, _ => [at_ "its step has more or other than the report states"]
    | _, _ => [at_ "its step occurs more than once"]
  | .ok _, _ => [at_ "its stated step is not one step, or the job has no steps"]
  | .error e, _ => [at_ s!"its stated step does not read as YAML: {e}"]

/-- Check 6 for one checker, on the workflow as read: its job exists under its name, has only the
keys `jobKeys`, exactly its condition and its runner, and has exactly one step equal to the stated
step as a mapping; no other step has that step's name. -/
def checkerCheck (wf : Yaml.Node) (c : Checker) : List String :=
  let at_ (msg : String) := s!"CI job {repr c.job}: {msg}"
  match (wf.get? "jobs").bind (·.get? c.key) with
  | none => [at_ s!"no job {c.key} in {c.workflow}"]
  | some job =>
    let keys : List String := match job with
      | .map entries => entries.map Prod.fst
      | _ => []
    (if job.get? "name" == some (.scalar c.job) then [] else [at_ s!"job {c.key} has another name"]) ++
    ((keys.filter (!jobKeys.contains ·)).map fun k => at_ s!"its key `{k}` is not one the report states") ++
    (if job.get? "if" == c.condition.map .scalar then [] else
      [at_ s!"its condition is {repr ((job.get? "if").map (·.render))}, the report states {repr c.condition}"]) ++
    (if job.get? "runs-on" == some (.scalar c.runner) then [] else [at_ "its runner is not the one the report states"]) ++
    stepCheck at_ c.step job

/-- Check 6 for the final roots' re-check, on its workflow as read and the required checks: the
workflow runs on main pushes, path-filtered pull requests and manual dispatch, nothing else
(`RootRecheck.when`); its job exists under its name, has only the keys `rootJobKeys`, exactly the
stated strategy, defaults and runner, and runs its step exactly (`stepCheck`); the stated matrix
has an architecture; and under no architecture's name is the job a required check. -/
def rootRecheckCheck (wf : Yaml.Node) (required : List String) (rr : RootRecheck) : List String :=
  let at_ (msg : String) := s!"CI job {repr rr.job}: {msg}"
  let stated (what text : String) (node : Option Yaml.Node) : List String :=
    match Yaml.parse text with
    | .ok n => if node == some n then [] else [at_ s!"its {what} is not the one the report states"]
    | .error e => [at_ s!"its stated {what} does not read as YAML: {e}"]
  let triggers : List String := match wf.get? "on" with
    | some (.map entries) =>
      let filtered := match entries.lookup "pull_request" with
        | some (.map [("paths", .seq (_ :: _))]) => true
        | _ => false
      if entries.map Prod.fst == ["push", "pull_request", "workflow_dispatch"] && filtered &&
          entries.lookup "push" == some (.map [("branches", .seq [.scalar "main"])]) &&
          entries.lookup "workflow_dispatch" == some .null then []
      else [at_ s!"the triggers of {rr.workflow} are not main pushes, path-filtered pull requests and manual dispatch"]
    | _ => [at_ s!"{rr.workflow} has no triggers"]
  let arches := matrixArches rr.strategy
  let requiredNames := (arches.map fun a => rr.job.replace "${{ matrix.arch }}" a).filter required.contains
  triggers ++ (if arches.isEmpty then [at_ "its stated matrix has no architecture"] else []) ++
  requiredNames.map (fun n => at_ s!"{repr n} is a required check; the report states it gates no landing") ++
  match (wf.get? "jobs").bind (·.get? rr.key) with
  | none => [at_ s!"no job {rr.key} in {rr.workflow}"]
  | some job =>
    let keys : List String := match job with
      | .map entries => entries.map Prod.fst
      | _ => []
    (if job.get? "name" == some (.scalar rr.job) then [] else [at_ s!"job {rr.key} has another name"]) ++
    ((keys.filter (!rootJobKeys.contains ·)).map fun k => at_ s!"its key `{k}` is not one the report states") ++
    stated "strategy" rr.strategy (job.get? "strategy") ++ stated "defaults" rr.defaults (job.get? "defaults") ++
    (if job.get? "runs-on" == some (.scalar rr.runner) then [] else [at_ "its runner is not the one the report states"]) ++
    stepCheck at_ rr.step job

/-- Whether `a.text` occurs in `body`. In a code file (`codeSuffixes`) an occurrence must start a
line after its indentation, so a commented-out line is not one; when `whole`, it must also end a
line. -/
def anchorOccurs (body : String) (a : Anchor) (whole : Bool) : Bool :=
  let code := codeSuffixes.any fun (sfx : String) => a.path.endsWith sfx
  let pieces := body.splitOn a.text
  (List.range (pieces.length - 1)).any fun k =>
    let before := ((pieces[k]!.splitOn "\n").getLast?.getD "")
    let after := pieces[k + 1]!
    (!code || before.all (· == ' ')) && (!whole || after.isEmpty || after.startsWith "\n")

/-- The header of the appendix's premise section; the section runs to the next header (`C. `). -/
def premiseHeader : String := "B. ASSUMED: the premise catalog `Concrete/PremiseCatalog.lean`"

/-- The introduction this gate expects of the premise section. The texts below are the gate's, not
the renderer's (`renderAppendix`, `renderSummary`): check 2 compares each rendered status with them. -/
def expectedPremiseIntro : List String :=
  wrap "" "" ("Each premise: id (trust class), assumed, its statement verbatim, what it locates, " ++
    "and the docstrings of those declarations and of the structure fields their definitions read.")

/-- The entry this gate expects of a premise in the premise section: its id and trust class, its
fingerprint, `assumed`, then its catalog statement, locations and the docstrings of what they locate,
verbatim. -/
def expectedPremiseEntry (mp : MeasuredPremise) : List String :=
  let p := mp.premise
  wrap "- " "  " s!"{premiseEntry p} [{mp.fingerprint}], assumed" ++
    wrap "  " "  " (sentence p.statement.render) ++
    wrap "  " "  " s!"Locates: {list (p.locations.map (·.render))}." ++
    mp.explained.flatMap fun (n, doc) =>
      wrap "  " "    " s!"{code n}: {if doc.isEmpty then "(no docstring)" else sentence doc}"

/-- The summary's item on the catalog this gate expects: the premise count by trust class, and the
catalog premises the composed theorem of the end theorem's chain keeps open
(`Concrete.Premises.ComposedTheorem.openBeyond`, checked by `scripts/checks/compiler/premise_catalog.lean`). -/
def expectedPremiseItem (r : Report) : List String :=
  let classes := [Premises.Trust.implementation, .toolchain, .environment].map fun t =>
    s!"{(r.premises.filter (·.trust == t)).length} {t.name}"
  let openIds := ((r.composed.find? fun c => some c.theoremName == Premises.endRoot r.endTheorem).map
    (·.openBeyond.map Premises.Key.id)).getD []
  wrap "- " "  " (s!"{r.premises.length} catalog premises ({", ".intercalate classes}); {openIds.length} open " ++
    s!"from the end theorem to a running LCB image (`Concrete.Premises.composed`): {list openIds}.")

/-- The header of the summary's trusted-base list (`renderSummary`). -/
def trustedHeader : String := "TRUSTED BASE (appendix B to D)"

/-- The line of the summary `lines` at which the catalog item (`expectedPremiseItem`) starts: the
second item (a line starting `- `) of the list after `trustedHeader`, which ends at the first empty
line. `none` without that header or second item. Check 2 compares the item there, and only there
the page scan skips it (`withoutComputed`). -/
def premiseItemAt (lines : List String) : Option Nat :=
  (lines.findIdx? (· == trustedHeader)).bind fun h =>
    let section_ := ((lines.drop (h + 1)).takeWhile (· != "")).zipIdx
    ((section_.filter (·.1.startsWith "- ")).map (h + 1 + ·.2))[1]?

/-- The lines of the summary's section on who checks a build this gate expects
(`Concrete.Premises.buildCheckLines`, whose text `scripts/checks/compiler/premise_catalog.lean` states
again and compares). -/
def expectedBuildChecks : List String :=
  Premises.buildCheckLines.flatMap fun l => wrap "- " "  " (if l.endsWith "." then l else l ++ ".")

/-- The first line after `buildChecksHeader` in `lines`, when the section there, up to the next empty line,
is exactly `expectedBuildChecks` and the header occurs once. -/
def buildChecksAt (lines : List String) : Option Nat :=
  if (lines.filter (· == buildChecksHeader)).length != 1 then none else
  (lines.findIdx? (· == buildChecksHeader)).bind fun h =>
    if (lines.drop (h + 1)).takeWhile (· != "") == expectedBuildChecks then some (h + 1) else none

/-- The status failures of the committed pages (check 2): the summary's section on who checks a build is
`expectedBuildChecks` (`buildChecksAt`); the appendix's premise section equals,
line for line, `expectedPremiseIntro` and each catalog premise's `expectedPremiseEntry` in catalog
order, and the summary has `expectedPremiseItem`'s lines where the catalog item belongs
(`premiseItemAt`). One failure per premise whose entry is
missing or differs, per entry of no catalog premise, and for the introduction; the section's order
is checked when nothing else in it fails. -/
def statusFailures (r : Report) (s : Snapshot) (summary appendix : String) : List String :=
  let lines : List String := appendix.splitOn "\n"
  let section_ : Option (List String) := match lines.findIdx? (· == premiseHeader) with
    | none => none
    | some start => some ((lines.drop (start + 1)).takeWhile fun (l : String) => !l.startsWith "C. ")
  let expected : List (Premises.Premise × List String) := s.premises.map fun mp => (mp.premise, expectedPremiseEntry mp)
  let item := expectedPremiseItem r
  let sumLines := summary.splitOn "\n"
  let itemFailures :=
    if (premiseItemAt sumLines).any (fun i => (sumLines.drop i).take item.length == item) then []
    else [s!"{summaryPath} does not state the catalog premises as the gate expects: {repr (" ".intercalate item)}"]
  let itemFailures := itemFailures ++ if (buildChecksAt sumLines).isSome then [] else
    [s!"{summaryPath} does not state who checks a build as the gate expects: {repr (" ".intercalate expectedBuildChecks)}"]
  match section_ with
  | none => [s!"{appendixPath} has no premise section ({premiseHeader})"] ++ itemFailures
  | some section_ =>
    -- The section's blocks, separated by blank lines: the introduction, then one per entry.
    let blocks : List (List String) := (section_.splitOn "").filter (!·.isEmpty)
    let intro := if blocks.head? == some expectedPremiseIntro then []
      else [s!"{appendixPath}: the premise section's introduction is not the one the gate expects"]
    let entries := blocks.drop 1
    let headOf (p : Premises.Premise) := s!"- {premiseEntry p} ["
    let perPremise := expected.filterMap fun ((p : Premises.Premise), (entry : List String)) =>
      match entries.filter (fun (b : List String) => b.head?.any (·.startsWith (headOf p))) with
      | [] => some s!"catalog premise {p.id} is missing from {appendixPath}"
      | [found] => if found == entry then none else
          some s!"catalog premise {p.id}: its entry in {appendixPath} is not the one the gate expects: {repr found}"
      | _ => some s!"catalog premise {p.id} has more than one entry in {appendixPath}"
    let stray := (entries.filter fun (b : List String) => !expected.any fun ((p : Premises.Premise), _) => b.head?.any (·.startsWith (headOf p))).map
      fun b => s!"{appendixPath} has a premise-section entry of no catalog premise: {repr b}"
    let failures := intro ++ perPremise ++ stray
    let order := if !failures.isEmpty ||
        section_ == expectedPremiseIntro ++ expected.flatMap (fun (_, entry) => [""] ++ entry) ++ [""] then []
      else [s!"{appendixPath}: the premise section is not in catalog order with single blank lines"]
    failures ++ order ++ itemFailures

/-- The free text of the report's data, by where it is: every string of `r` that a renderer prints
besides what it reads from Lean (names, docstrings, statements, fingerprints, axioms), with the
catalog's premise statements and the composed theorem's scope and image text. -/
def Report.prose (r : Report) (inputs : Inputs) : List (String × Premises.Prose) :=
  let text (place s : String) : String × Premises.Prose := (place, [.text s])
  let anchors (place : String) (as : List Anchor) :=
    as.flatMap fun a => [text s!"{place} anchor path" a.path, text s!"{place} anchor" a.text]
  let runs (place : String) : Runs → List (String × Premises.Prose)
    | .landing jobs => jobs.map (text s!"{place} job")
    | .onDemand path => [text s!"{place} path" path]
    | .notBuilt => []
  let rr := r.rootRecheck
  r.premises.map (fun p => (s!"premise {p.id} statement", p.statement)) ++
    r.composed.flatMap (fun c => [(s!"composed {c.id} scope", c.scope), (s!"composed {c.id} image step", c.image)]) ++
    r.checkers.flatMap (fun c =>
      [text "checker name" c.name, text "checker tool" c.tool, text "checker job" c.job,
        text "checker key" c.key] ++ c.condition.toList.map (text s!"checker {c.key} condition") ++
      [text s!"checker {c.key} when" c.when, text s!"checker {c.key} when, short" c.whenShort,
        text s!"checker {c.key} runner" c.runner, text s!"checker {c.key} step" c.step] ++
      anchors s!"checker {c.key}" c.anchors) ++
    rr.tools.map (text "final roots tool") ++
    [text "final roots counts" rr.counts, text "final roots workflow" rr.workflow, text "final roots key" rr.key, text "final roots job" rr.job,
      text "final roots strategy" rr.strategy, text "final roots defaults" rr.defaults,
      text "final roots runner" rr.runner, text "final roots step" rr.step, text "final roots when" rr.when,
      text "final roots when, short" rr.whenShort] ++ anchors "final roots" rr.anchors ++
    r.trusted.flatMap (fun t => [text s!"trusted {t.what}" t.what, (s!"trusted {t.what}, short", t.short),
      (s!"trusted {t.what}", t.plain), text s!"trusted {t.what} owner" t.owner] ++ anchors s!"trusted {t.what}" t.anchors) ++
    r.tests.flatMap (fun t => [text s!"test {t.row}" t.row, (s!"test {t.row}, short", t.short),
      (s!"test {t.row}", t.plain inputs)] ++ runs s!"test {t.row}" t.runs ++ anchors s!"test {t.row}" t.anchors) ++
    r.notCovered.flatMap (fun g => [(s!"not covered: {g.short.render}, short", g.short),
      (s!"not covered: {g.short.render}", g.plain), text s!"not covered: {g.short.render}, owner" g.owner]) ++
    r.openIssues.flatMap (fun f => [text s!"open issue {f.id}" f.id, (s!"open issue {f.id}", f.plain)]) ++
    r.reviewerPacket.flatMap (fun (path, why) => [text "reviewer packet path" path, text s!"reviewer packet {path}" why]) ++
    [text "audit" audit]

/-- The header of the appendix's claim section; the section runs to the premise section
(`premiseHeader`). -/
def claimsHeader : String := "A. PROVED, checked by the Lean kernel"

/-- The entry this gate expects of a claim in the appendix's claim section (`claimsHeader`): its
head (name and registered statement, `claimHead`), fingerprint and library, its docstring, its
shape (`shapeText`), its axioms when they are not the section's common set (`commonAxioms`), then
its statement. The text is the gate's, not the renderer's (`renderAppendix`): the free-prose scan
skips an entry only where the page holds exactly this. -/
def expectedClaimEntry (common : List Name) (m : Measured) : List String :=
  wrap "- " "  " s!"{claimHead m} [{m.fingerprint}] (library {m.library})" ++
    wrap "  " "  " (sentence m.text) ++ wrap "  " "  " (shapeText m.shape) ++
    (if m.axioms == common then [] else [s!"  Axioms: {if m.axioms.isEmpty then "none" else names m.axioms}."]) ++
    ["  Statement:"] ++ indented "    " m.statement

/-- The lines `lines` of the page at `path` without what the gate computes or reads from Lean at the
exact place it puts it, and nothing else:

* on the appendix, in its claim section (`claimsHeader`), the block after the introduction at
  position `i` when it equals the `i`th claim's `expectedClaimEntry`: those blocks print Lean's own
  names, types and shapes, which may name a premise proposition
  (`Concrete.Premises.P_registered_print`), and the docstring the scan reads at the source
  (`Snapshot.quotedDocstrings`). A block that differs, or a line copied elsewhere, stays and is
  scanned;
* on the appendix, its premise section (`premiseHeader` up to the next `C. ` header), which check 2
  compares line for line with the gate's texts;
* on the summary, the catalog item (`expectedPremiseItem`) at the line where it belongs
  (`premiseItemAt`), and the section on who checks a build (`buildChecksAt`), which check 2 compares there. A copy anywhere else, on either page, stays and
  is scanned. -/
def withoutComputed (r : Report) (s : Snapshot) (path : String) (lines : List String) : List String :=
  if path == summaryPath then
    let lines := match buildChecksAt lines with
      | some i => lines.take i ++ lines.drop (i + expectedBuildChecks.length)
      | none => lines
    let item := expectedPremiseItem r
    match premiseItemAt lines with
    | some i => if (lines.drop i).take item.length == item then lines.take i ++ lines.drop (i + item.length) else lines
    | none => lines
  else
    let lines := match lines.findIdx? (· == claimsHeader) with
      | none => lines
      | some start =>
        let rest := lines.drop (start + 1)
        let body := rest.takeWhile fun (l : String) => !l.startsWith "B. "
        let expected := s.claims.map (expectedClaimEntry (commonAxioms s))
        let blocks := body.splitOn ""
        let kept := blocks.headD [] ++ ((blocks.drop 1).zipIdx.flatMap fun (block, i) =>
          if expected[i]? == some block then [] else "" :: block)
        lines.take (start + 1) ++ kept ++ rest.drop body.length
    match lines.findIdx? (· == premiseHeader) with
    | none => lines
    | some start => lines.take start ++ (lines.drop (start + 1)).dropWhile fun (l : String) => !l.startsWith "C. "

/-- The free-prose failures (check 8), each through the one scan `Concrete.Premises.textRefusals`
(a status word, a literal premise id or a catalog id in the texts
`Concrete.Premises.scanTexts` reads), which `Concrete.Premises.Prose.refusals` also applies:

* at the source, each refusal (`Concrete.Premises.Prose.refusals` with `declared`: that scan of what
  it renders as, or a declaration it names that `declared` does not hold) of the report's data
  (`Report.prose`);
* at the source, each refusal of each docstring the report quotes, complete as Lean returns it
  (`Snapshot.quotedDocstrings`): no docstring and no paragraph of one is exempt;
* on each generated page, each refusal of everything but what the gate computes or reads from
  Lean at the exact place it puts it (`withoutComputed`): every other line is scanned. -/
def proseFailures (declared : Name → Bool) (r : Report) (s : Snapshot) (pages : Pages) : List String :=
  let source := (r.prose s.inputs).flatMap fun (place, prose) =>
    (prose.refusals declared).map fun reason => s!"free prose ({place}): {reason}"
  let docstrings := s.quotedDocstrings.flatMap fun (n, doc) =>
    (Premises.textRefusals doc).map fun reason => s!"the quoted docstring of {n}: {reason}"
  let rendered := [(summaryPath, pages.summary), (appendixPath, pages.appendix)].flatMap fun (path, page) =>
    (Premises.textRefusals ("\n".intercalate (withoutComputed r s path (page.splitOn "\n")))).map fun reason =>
      s!"{path}, outside the lines the gate computes: {reason}"
  source ++ docstrings.eraseDups ++ rendered

/-- The gate: the generated report and every failure. It fails when

1. a committed file (summary or appendix) differs from the generated one (staleness: a changed
   statement, docstring, catalog entry, fingerprint or axiom set causes it); a failure of this
   check starts with `stale:`;
2. the generated appendix's premise section (`premiseHeader`) is not, line for line, the gate's
   introduction and each catalog premise's entry (`expectedPremiseEntry`: id, trust class,
   fingerprint, `assumed`, then the catalog statement, locations and docstrings verbatim) in
   catalog order, or the generated summary lacks the gate's item on the catalog
   (`expectedPremiseItem`: the counts and the premises the composed theorem keeps open)
   (`statusFailures`). The status texts are the gate's own, so a rendering that words a premise
   otherwise, or adds any line to its entry, fails; with check 1, the committed pages carry them;
3. the committed summary exceeds `pageLines` lines or a line of it `pageColumns` characters;
4. a claimed theorem has no docstring, or a catalog premise locates a declaration the
   environment does not have;
5. a claimed theorem is not a theorem of the environment, or a registered one does not conclude its
   registered statement; the end theorem is not a claim; a definition a test prints or a subject
   is not a definition;
6. a CI job the report names is not a line of `required-checks.txt`, or is one although the kernel audit runs
   it, or the audit's aggregate does not need it (`auditCheck`); the landing or the audit workflow does not read as
   YAML (`Yaml.parse`), its triggers are not `workflowTriggers` or `auditTriggers` (`triggersCheck`) or a
   checker's job does not run its step exactly as stated (`checkerCheck`); the final roots' workflow does not
   read as YAML or does not run, or runs as a required check, as the report states
   (`rootRecheckCheck`); a reported `#guard` is not live in its
   file (`liveGuards`); a path the report names does not exist; or an anchor's text does not occur
   in its file (`anchorOccurs`: in code, at a line's start; a checker's, as whole lines);
7. `flake.lock` does not parse, has a duplicate key or has no nixpkgs revision;
8. prose names a premise or states a premise status (`proseFailures`): the report's data
   (`Report.prose`, the catalog prose included) names a premise (a literal `P_` id or a catalog id;
   prose has no premise part, so no premise is named there at all), contains a status word of
   `Concrete.Premises.statusWords`, or names a declaration the environment lacks
   (`Concrete.Premises.Prose.refusals`); a docstring the report quotes has a premise id or such a
   word; or a generated page has one outside what the gate computes at the place it puts it
   (`withoutComputed`: check 2's premise section and catalog item, and the section-A claim blocks
   equal to `expectedClaimEntry`). Every
   scan reads its text through `Concrete.Premises.scanTexts`.

Each run has its own heartbeat budget (`withCurrHeartbeats`), so the controls' many runs do not
exhaust one command's. -/
def gate (g : Gate) : TermElabM (Pages × List String) := withCurrHeartbeats do
  let r := g.report
  let read (path : String) : TermElabM String := do
    match ← g.checkout path with
    | some text => return text
    | none => throwError "trust report: {path} is missing"
  -- The workflow as read, for check 6 and the jobs' fingerprints.
  let wf : Except String Yaml.Node := match ← g.checkout workflow with
    | none => .error "it does not exist"
    | some text => Yaml.parse text
  let auditWf : Except String Yaml.Node := match ← g.checkout auditWorkflow with
    | none => .error "it does not exist"
    | some text => Yaml.parse text
  let rr := r.rootRecheck
  let rootWf : Except String Yaml.Node := match ← g.checkout rr.workflow with
    | none => .error "it does not exist"
    | some text => Yaml.parse text
  -- Check 7.
  let inputs : Inputs := {
    leanToolchain := (← read "lean-toolchain").trimAscii.toString
    nixpkgsRev := ← match nixpkgsRev (← read "flake.lock") with
      | .ok rev => pure rev
      | .error e => throwError "trust report: flake.lock: {e}"
    corpusFiles := ConcreteChecks.IndependentSpec.Compare.buildCorpus.length
    fragmentFiles := ConcreteChecks.IndependentSpec.Agreement.fragment.length
    jobs := (r.checkers.map fun c => (c.key, match if c.audit then auditWf else wf with
      | .ok n => ((n.get? "jobs").bind (·.get? c.key)).map jobFingerprint |>.getD "missing"
      | .error _ => "unreadable")) ++ [(rr.key, match rootWf with
      | .ok n => ((n.get? "jobs").bind (·.get? rr.key)).map jobFingerprint |>.getD "missing"
      | .error _ => "unreadable")] }
  let snap ← measure r g.reader inputs g.nodes
  let pages := g.render r snap
  let mut failures : Array String := #[]
  -- Check 1.
  let mut committedPages : List (String × String) := []
  for (path, generated) in [(summaryPath, pages.summary), (appendixPath, pages.appendix)] do
    match ← g.checkout path with
    | none =>
      failures := failures.push s!"{path} is missing; generate it with `lake lean scripts/checks/compiler/trust_report.lean`"
    | some committed =>
      committedPages := committedPages ++ [(path, committed)]
      if committed != generated then
        let c := committed.splitOn "\n"
        let p := generated.splitOn "\n"
        let first := ((List.range (max c.length p.length)).find? fun n => c[n]? != p[n]?).getD 0
        failures := failures.push (s!"stale: {path} differs from the generated file from line {first + 1}: committed " ++
          s!"{repr (c[first]?.getD "")}, generated {repr (p[first]?.getD "")}; regenerate with " ++
          "`lake lean scripts/checks/compiler/trust_report.lean` and review the diff")
  -- Check 2.
  -- On the generated pages, which check 1 compares with the committed ones, so a stale page fails
  -- check 1 alone.
  failures := failures ++ (statusFailures r snap pages.summary pages.appendix).toArray
  -- Check 8, on the generated pages for the same reason.
  failures := failures ++ (proseFailures (← getEnv).contains r snap pages).toArray
  -- Check 3.
  if let some committed := committedPages.lookup summaryPath then
    let lines := ((committed.splitOn "\n").reverse.dropWhile (· == "")).reverse
    if lines.length > pageLines then
      failures := failures.push s!"{summaryPath} has {lines.length} lines, more than {pageLines}"
    for (l, n) in lines.zipIdx do
      if l.length > pageColumns then
        failures := failures.push s!"{summaryPath}:{n + 1} has {l.length} characters, more than {pageColumns}"
  -- Checks 4 and 5.
  let env ← getEnv
  for m in snap.claims do
    failures := failures ++ (← theoremCheck m.claim).toArray
    if env.contains m.claim.theoremName && m.text.isEmpty then
      failures := failures.push s!"{m.claim.theoremName} has no docstring to render"
  for p in r.premises do
    for d in locatedDeclarations p do
      unless env.contains d do
        failures := failures.push s!"catalog premise {p.id} locates {d}, which is not in the environment"
  unless r.claims.any (·.theoremName == r.endTheorem) do
    failures := failures.push s!"the end theorem {r.endTheorem} is not a claim"
  unless r.composed.any fun c => some c.theoremName == Premises.endRoot r.endTheorem do
    failures := failures.push s!"the end theorem {r.endTheorem} is the byte root of no composed theorem's chain"
  for d in r.tests.flatMap (·.definitions) ++ r.subjects do
    unless (match env.find? d with | some (.defnInfo _) => true | _ => false) do
      failures := failures.push s!"{d} is not a definition"
  -- Check 6.
  let required := ((← read "required-checks.txt").splitOn "\n").filter fun l => !l.isEmpty && !l.startsWith "#"
  let jobs := (r.checkers.filter (!·.audit)).map (·.job) ++ r.tests.flatMap fun t => match t.runs with
    | .landing js => js
    | _ => []
  for j in jobs do
    unless required.contains j do failures := failures.push s!"CI job {repr j} is not in required-checks.txt"
  match wf with
  | .error e => failures := failures.push s!"{workflow}: {e}"
  | .ok wf =>
    failures := failures ++ (triggersCheck workflow workflowTriggers wf).toArray
    for c in r.checkers.filter (!·.audit) do failures := failures ++ (checkerCheck wf c).toArray
  match auditWf with
  | .error e => failures := failures.push s!"{auditWorkflow}: {e}"
  | .ok wf =>
    failures := failures ++ (triggersCheck auditWorkflow auditTriggers wf).toArray
    for c in r.checkers.filter (·.audit) do
      failures := failures ++ (checkerCheck wf c ++ auditCheck wf required c).toArray
  match rootWf with
  | .error e => failures := failures.push s!"{rr.workflow}: {e}"
  | .ok rootWf => failures := failures ++ (rootRecheckCheck rootWf required rr).toArray
  for t in r.tests do
    for gd in t.guards do
      match ← g.checkout gd.path with
      | none => failures := failures.push s!"guard file {gd.path} does not exist"
      | some text =>
        match ← liveGuards gd.path text with
        | .error e => failures := failures.push s!"guard file {gd.path}: {e}"
        | .ok live =>
          unless live.contains gd.term do
            failures := failures.push s!"guard `#guard {← ppExpr gd.term}` is not live in {gd.path}"
  let paths := r.tests.filterMap (fun t => match t.runs with
    | .onDemand path => some path
    | _ => none) ++ r.reviewerPacket.map (·.1)
  for p in paths do
    if (← g.checkout p).isNone then failures := failures.push s!"path {p} does not exist"
  -- A checker's anchors are the lines its step runs: whole lines.
  let anchors : List (Anchor × Bool) := r.checkers.flatMap (·.anchors.map (·, true)) ++
    (rr.anchors ++ r.trusted.flatMap (·.anchors) ++ r.tests.flatMap (·.anchors)).map (·, false)
  for path in (anchors.map (·.1.path)).eraseDups do
    match ← g.checkout path with
    | none => failures := failures.push s!"anchor file {path} does not exist"
    | some body =>
      for (a, whole) in anchors.filter (·.1.path == path) do
        unless anchorOccurs body a whole do
          failures := failures.push s!"anchor text {repr a.text} does not occur in {path}"
  return (pages, failures.toList)

/-! ## Controls -/

/-- A declaration lookup that answers `n` with `change` applied to the environment's answer. -/
def override (n : Name) (change : Decl → Decl) : Name → MetaM (Option Decl) := fun m => do
  let d ← envDecl m
  return if m == n then d.map change else d

/-- A checkout in which `path` reads as `text`. -/
def withFile (base : Checkout) (path : String) (text : Option String) : Checkout := fun p =>
  if p == path then pure text else base p

/-- A checkout in which `path` reads with every `old` replaced by `new`. -/
def edited (base : Checkout) (path old new : String) : Checkout := fun p => do
  let text ← base p
  return if p == path then text.map fun t => t.replace old new else text

/-- A checkout whose committed files are what `g` generates: a control that changes the report or
the renderer isolates its check from staleness by committing the regenerated files. -/
def regenerated (g : Gate) : TermElabM Gate := do
  let (pages, _) ← gate g
  let summary := withFile g.checkout summaryPath (some pages.summary)
  return { g with checkout := withFile summary appendixPath (some pages.appendix) }

/-- A failure list's shape: exactly one failure, starting with `prefix`. -/
def onlyFailure (pre : String) (failures : List String) : Bool :=
  match failures with
  | [f] => f.startsWith pre
  | _ => false

/-- A failure list's shape: staleness of at least one committed file, and nothing else. -/
def onlyStale (failures : List String) : Bool :=
  !failures.isEmpty && failures.all (·.startsWith "stale: ")

/-- `page` with lines added until it has one more than `pageLines`. -/
def padded (page : String) : String :=
  let l := page.splitOn "\n"
  "\n".intercalate (l.dropLast ++ List.replicate (pageLines + 1 - (l.length - 1)) "x" ++ [""])

/-- `page` with its first line replaced by one character more than `pageColumns`. -/
def widened (page : String) : String :=
  "\n".intercalate ((page.splitOn "\n").set 0 (String.ofList (List.replicate (pageColumns + 1) 'x')))

/-- `e` with `True ∧` put in front of the body under its lambdas: a weaker statement of the same type. -/
partial def weakenBody : Expr → Expr
  | .lam n t b bi => .lam n t (weakenBody b) bi
  | e => mkAnd (mkConst ``True) e

/-- `e` under its lambdas with the body replaced by `c`: well typed when `c` has the body's type. -/
partial def constBody (c : Expr) : Expr → Expr
  | .lam n t b bi => .lam n t (constBody c b) bi
  | _ => c

/-- The same with the body replaced by `True` (a proposition's body, so well typed there). -/
def trivialBody : Expr → Expr := constBody (mkConst ``True)

/-- A private declaration a claim reaches: `ConcreteSpec.Project.Manifest.bareKeyChar`, the characters a
bare key of the manifest may hold. -/
def privateKeyChar : Name := mkPrivateNameCore `ConcreteSpec.Spec.Manifest `ConcreteSpec.Project.Manifest.bareKeyChar

/-- The leanchecker invocation and the same invocation without `ConcreteSpecEvidence`. -/
def changedReplay : String × String :=
  ("--verbose ConcreteSpec ConcreteSpecEvidence >", "--verbose ConcreteSpec >")

/-- What each image claim's extracted shape must hold: its hypotheses (the registered claim
takes the handoff as one; the traced claim derives it from `planned` and `accepted`), the launch
and run conditions inside its conclusion, and the successful run its arguments carry. -/
def imageShapes : List (Name × List String × List String × List String) :=
  let conditions := [s!"`{``Concrete.ImageTheorem.LaunchReady}`", s!"`{``Concrete.ImageTheorem.RunReady}`"]
  [(``Concrete.Slice0EndToEnd.registered_lcb_image,
     [s!"`{``Concrete.Premises.RegistryLCBHandoffs}`", s!"`{``Concrete.Premises.RegistryLCBPremises}`"],
     conditions, ["run.ran (=)"]),
   (``Concrete.Slice0EndToEnd.registered_llvm_image,
     [s!"print (`{``Concrete.Premises.P_registered_print}`)",
      s!"handoff (`{``Concrete.Premises.RegistryLLVMHandoffs}`)",
      s!"premises (`{``Concrete.Premises.RegistryLLVMPremises}`)"],
     conditions, ["run.ran (=)"]),
   (``Concrete.Native.lcb_tracedImage,
     ["planned (=)", "accepted (=)", s!"premises (`{``Concrete.Premises.RegistryLCBPremises}`)"],
     conditions, ["run.ran (=)"])]

/-- Each control: a name and whether its gate run produced exactly the failures it must. Every
control runs the whole gate (`gate`), so dropping a check from it makes its control fail. -/
def controls : TermElabM (List (String × Bool)) := do
  let real := { Gate.real with nodes := some (← IO.mkRef {}) }
  let (pages, baseline) ← gate real
  let run (g : Gate) (pre : String) : TermElabM Bool := return onlyFailure pre (← gate g).2
  let stale (g : Gate) : TermElabM Bool := return onlyStale (← gate g).2
  let withLookup (n : Name) (change : Decl → Decl) : Gate :=
    { real with reader := { real.reader with lookup := override n change, changed := [n] } }
  let withPremise (id : String) (change : Premises.Premise → Premises.Premise) : Gate :=
    { real with report := { real.report with premises := real.report.premises.map fun p => if p.id == id then change p else p } }
  let withClaims (change : Claim → Claim) : Gate :=
    { real with report := { real.report with claims := real.report.claims.map change } }
  let mut out : List (String × Bool) := []
  -- Check 1: a reworded committed line of either file; a changed statement, reached definition
  -- (a proposition or a function), docstring, catalog statement, located declaration or axiom set
  -- leaves the committed files stale. A changed body of the compiler under proof does not.
  for (path, page) in [(summaryPath, pages.summary), (appendixPath, pages.appendix)] do
    out := out ++ [(s!"staleness rejects a reworded committed line of {path}", ← stale
      { real with checkout := withFile real.checkout path (some ("\n".intercalate ((page.splitOn "\n").set 0 "Reworded"))) })]
    out := out ++ [(s!"the gate rejects a missing {path}", ← run
      { real with checkout := withFile real.checkout path none } s!"{path} is missing")]
  out := out ++ [("staleness rejects AcceptedEquivalent's body replaced by True", ← stale
    (withLookup acceptedEquality fun d => { d with value := d.value.map trivialBody }))]
  out := out ++ [("staleness rejects a changed function a statement reaches (`Compare.verdict` always `.same`)", ← stale
    (withLookup ``ConcreteChecks.IndependentSpec.Compare.verdict fun d =>
      { d with value := d.value.map (constBody (mkConst ``ConcreteChecks.IndependentSpec.Compare.Verdict.same)) }))]
  out := out ++ [("staleness rejects a changed private definition a claim reaches (`Manifest.bareKeyChar` " ++
      "always true)", (← getEnv).contains privateKeyChar && (← stale
    (withLookup privateKeyChar fun d => { d with value := d.value.map (constBody (mkConst ``Bool.true)) })))]
  out := out ++ [("staleness rejects a changed later paragraph of a docstring a premise explains (`StderrReady`)", ← stale
    (withLookup ``Concrete.NativeImage.Arm64Run.StderrReady fun d => { d with doc := d.doc.map (· ++ "\n\nAppended.") }))]
  out := out ++ [("staleness rejects a changed body of a reported guard's function (`acceptedAgree` always true)", ← stale
    (withLookup ``ConcreteChecks.IndependentSpec.Compare.acceptedAgree fun d =>
      { d with value := d.value.map (constBody (mkConst ``Bool.true)) }))]
  out := out ++ [("staleness rejects a changed registered statement (`Slice0SourceToLCB`)", ← stale
    (withLookup ``Concrete.Premises.Slice0SourceToLCB fun d => { d with value := d.value.map weakenBody }))]
  out := out ++ [("staleness rejects a changed definition a statement reaches (`SourceLCBRefines`)", ← stale
    (withLookup ``Concrete.Slice0EndToEnd.SourceLCBRefines fun d => { d with value := d.value.map weakenBody }))]
  out := out ++ [("staleness rejects a weakened unregistered claim (`forbidsAt_unique`)", ← stale
    (withLookup `Concrete.Driver.Refusals.forbidsAt_unique fun d => { d with type := mkConst ``True }))]
  out := out ++ [("staleness rejects a changed docstring (`refusal_complete`)", ← stale
    (withLookup `Concrete.Driver.Refusals.refusal_complete fun d => { d with doc := some "Reworded." }))]
  out := out ++ [("staleness rejects a changed field docstring a premise explains (`stderrAndExitAvailable`)", ← stale
    (withLookup ``Concrete.ImageTheorem.NativeModels.stderrAndExitAvailable fun d => { d with doc := some "Reworded." }))]
  out := out ++ [("staleness rejects a changed catalog statement (`P_stderr_exit`)", ← stale
    (withPremise "P_stderr_exit" fun p => { p with statement := p.statement ++ [.text " reworded"] }))]
  out := out ++ [("staleness rejects a changed declaration a premise locates (`P_output_directory_exclusive`)", ← stale
    (withLookup ``Concrete.Premises.P_output_directory_exclusive fun d => { d with value := d.value.map weakenBody }))]
  -- The summary states the end theorem's own axioms and the image claim's: changing only one
  -- claim's set makes the summary stale, not only the appendix.
  for n in [Premises.endTheorem, ``Concrete.Slice0EndToEnd.registered_lcb_image] do
    let (_, failures) ← gate { real with reader := { real.reader with axioms := fun m => do
        let axs ← envAxioms m
        return if m == n then axs.erase ``Quot.sound else axs } }
    out := out ++ [(s!"staleness of the summary rejects a changed axiom set of {n} alone (without `Quot.sound`)",
      onlyStale failures && failures.any (·.startsWith s!"stale: {summaryPath}"))]
  out := out ++ [("a changed body of the compiler under proof (`Driver.production`) leaves the files current",
    baseline.isEmpty && (← gate (withLookup ``Concrete.Driver.production fun d => { d with value := d.value.map trivialBody })).2.isEmpty)]
  -- The image claims list the handoff, the premises and the launch and run conditions.
  let snap ← withCurrHeartbeats <| measure real.report real.reader
    { leanToolchain := "", nixpkgsRev := "", corpusFiles := 0, fragmentFiles := 0 } real.nodes
  for (n, hypotheses, conditions, carried) in imageShapes do
    let ok := match snap.claims.find? (·.claim.theoremName == n) with
      | some m => hypotheses.all (m.shape.hypotheses.contains ·) && conditions.all (m.shape.conditions.contains ·) &&
          carried.all (m.shape.carried.contains ·)
      | none => false
    out := out ++ [(s!"the extracted shape of the image claim {n} has its handoff or the hypotheses deriving it, " ++
      "its premises, launch and run conditions and run", ok)]
  -- Check 2: a renderer that omits one premise, its files committed.
  for p in real.report.premises do
    let dropping := { real with render := fun r s => render r { s with premises := s.premises.filter (·.premise.id != p.id) } }
    out := out ++ [(s!"coverage rejects an appendix without {p.id}", ← run (← regenerated dropping)
      s!"catalog premise {p.id} is missing")]
  -- Check 2: a renderer wording a premise (`P_rt`) other than `assumed`; one keeping `assumed` and
  -- adding that it is retired by what the catalog's roadmap row named (the earlier wording, `P_rt`)
  -- or not needed by the image claim (`P_isa`); one adding a line `closed by R-0754` to an entry
  -- (`P_loader`), a wording no list of status words names; a summary calling the composed
  -- theorem's open premises gone (a word of the same length, so the budget check is unaffected);
  -- its files committed.
  let reworded (id old new : String) : Gate := { real with render := fun r s =>
    let p := render r s
    let head := s!"- `{id}` ("
    { p with appendix := "\n".intercalate ((p.appendix.splitOn "\n").map fun l =>
        if l.startsWith head then l.replace old new else l) } }
  let entryFailure (id : String) := s!"catalog premise {id}: its entry in {appendixPath} is not the one the gate expects"
  out := out ++ [("a renderer change: the status check rejects a premise (P_rt) worded `open` instead of `assumed`", ← run (← regenerated
    (reworded "P_rt" s!"], {Premises.assumed}" "], open")) (entryFailure "P_rt"))]
  out := out ++ [("a renderer change: the status check rejects a premise (P_rt) worded `assumed (retired by R-0621)`", ← run (← regenerated
    (reworded "P_rt" s!"], {Premises.assumed}" s!"], {Premises.assumed} (retired by R-0621)")) (entryFailure "P_rt"))]
  out := out ++ [("a renderer change: the status check rejects a premise (P_isa) worded `assumed (not needed …)`", ← run (← regenerated
    (reworded "P_isa" s!"], {Premises.assumed}" s!"], {Premises.assumed} (not needed by the image claim)"))
    (entryFailure "P_isa"))]
  out := out ++ [("a renderer change: the status check rejects an entry (P_loader) with a line `closed by R-0754`", ← run (← regenerated
    (reworded "P_loader" s!"], {Premises.assumed}" s!"], {Premises.assumed}\n  closed by R-0754."))
    (entryFailure "P_loader"))]
  let gone := { real with render := fun r s => let p := render r s
    { p with summary := p.summary.replace " open from the end theorem" " gone from the end theorem" } }
  -- The changed item is no line the gate computes, so the premise ids on it are refused too.
  let goneFailures := (← gate (← regenerated gone)).2
  out := out ++ [("a renderer change: the status check rejects a summary calling the open premises gone",
    goneFailures.head?.any (·.startsWith s!"{summaryPath} does not state the catalog premises as the gate expects") &&
      goneFailures.length > 1 && (goneFailures.drop 1).all fun f =>
        f.startsWith s!"{summaryPath}, outside the lines the gate computes: " &&
          ((f.splitOn ": a literal premise id").length > 1 || (f.splitOn ": catalog id P_").length > 1))]
  -- Check 2: a renderer calling a compiler-checked build kernel-checked, or leaving out who checks it.
  -- The changed section is no line the gate computes, so the premise ids on it are refused too.
  let checksChanged (change : String → String) : TermElabM Bool := do
    let failures := (← gate (← regenerated { real with render := fun r s => let p := render r s
      { p with summary := change p.summary } })).2
    return failures.head?.any (·.startsWith s!"{summaryPath} does not state who checks a build") &&
      (failures.drop 1).all (·.startsWith s!"{summaryPath}, outside the lines the gate computes: ")
  out := out ++ [("a renderer change: the status check rejects a summary calling every published build kernel-checked",
    ← checksChanged (·.replace "- compiler-checked: every" "- kernel-checked: every"))]
  out := out ++ [("a renderer change: the status check rejects a summary without who checks a build",
    ← checksChanged fun page =>
      "\n".intercalate ((page.splitOn "\n").filter fun l => l != buildChecksHeader && !expectedBuildChecks.contains l))]
  -- Check 8 at the source, through the real renderers, the files committed: the `notCovered` row
  -- R-0754 owns gaining Claude's text (both rules), a premise id without a status word, a status
  -- word without a premise id, Codex's round-11 attribution `P_loader is proved by` the stack
  -- theorem (refused for the id, whatever it claims), Codex's round-11 `.decl` named `P_loader`
  -- (refused for the id and as no declaration), a declaration the environment lacks (that rule
  -- alone) or `not  needed` with two spaces (the normalized status scan); each at the source and,
  -- where the appendix prints the row, on the page; a catalog statement (`P_rt`) gaining a status
  -- word, which check 2's equality cannot see because both sides print the statement; a renderer
  -- writing Codex's line outside the lines the gate computes, or naming the kernel's premise on the
  -- summary's kernel line; a quoted docstring gaining a status word (no docstring is exempt).
  let exactly (g : Gate) (expected : List String) : TermElabM Bool := return (← gate (← regenerated g)).2 == expected
  let gapGate (extra : Premises.Prose) : Gate := { real with report := { real.report with
    notCovered := real.report.notCovered.map fun g => if g.owner == "R-0754" then { g with plain := g.plain ++ extra } else g } }
  let gapPlace := match real.report.notCovered.find? (·.owner == "R-0754") with
    | some g => s!"free prose (not covered: {g.short.render}): "
    | none => "no R-0754 row: "
  let page (reason : String) := s!"{appendixPath}, outside the lines the gate computes: {reason}"
  let pageRetire := page "status word \"retire\""
  let pageIds := [page "a literal premise id", page "catalog id P_loader"]
  let gapIds := [gapPlace ++ "a literal premise id", gapPlace ++ "catalog id P_loader"]
  out := out ++ [("free prose: the R-0754 row of notCovered gaining `; P_loader retired by R-0754`", ← exactly
    (gapGate [.text "; P_loader retired by R-0754"])
    ([gapPlace ++ "status word \"retire\""] ++ gapIds ++ [pageRetire] ++ pageIds))]
  out := out ++ [("free prose: the R-0754 row of notCovered naming P_loader, no status word", ← exactly
    (gapGate [.text "; see P_loader"]) (gapIds ++ pageIds))]
  out := out ++ [("free prose: the R-0754 row of notCovered gaining Codex's round-11 `P_loader is proved by` the stack theorem", ← exactly
    (gapGate [.text "; P_loader is proved by ", .decl ``Concrete.Certificate.ImageClaim.checkedStackAdequate])
    (gapIds ++ pageIds))]
  out := out ++ [("free prose: the R-0754 row of notCovered with Codex's round-11 unresolved `.decl` named `P_loader`", ← exactly
    (gapGate [.text "; see ", .decl `P_loader])
    (gapIds ++ [gapPlace ++ "P_loader is not a declaration"] ++ pageIds))]
  out := out ++ [("free prose: the R-0754 row of notCovered naming an unknown declaration, no premise id", ← exactly
    (gapGate [.text "; see ", .decl `ConcreteChecks.TrustReport.noSuchDeclaration])
    [gapPlace ++ "ConcreteChecks.TrustReport.noSuchDeclaration is not a declaration"])]
  out := out ++ [("free prose: the R-0754 row of notCovered with `not  needed`, two spaces", ← exactly
    (gapGate [.text "; the stack proof is not  needed"])
    [gapPlace ++ "status word \"not needed\"", page "status word \"not needed\""])]
  out := out ++ [("free prose: the R-0754 row of notCovered with a status word, no premise id (rule B)", ← exactly
    (gapGate [.text "; the loader premise is retired by R-0754"]) [gapPlace ++ "status word \"retire\"", pageRetire])]
  out := out ++ [("free prose: a catalog statement (P_rt) gaining `(retired by R-0621)`", ← exactly
    (withPremise "P_rt" fun p => { p with statement := p.statement ++ [.text " (retired by R-0621)"] })
    ["free prose (premise P_rt statement): status word \"retire\""])]
  let codexLine := { real with render := fun r s => let p := render r s
    { p with appendix := p.appendix.replace "\nH. FOR AN OUTSIDE REVIEWER" "\nP_loader retired by R-0754.\nH. FOR AN OUTSIDE REVIEWER" } }
  out := out ++ [("free prose: a renderer writing `P_loader retired by R-0754.` outside the lines the gate computes", ← exactly
    codexLine ([pageRetire] ++ pageIds))]
  -- Codex's round-15 probe: a status word inside angle brackets, which the plain-text appendix prints
  -- literally; `<discharged>` is not an inline tag (`Concrete.Premises.inlineTag`), so it is text.
  let bracketed := { real with render := fun r s => let p := render r s
    { p with appendix := p.appendix.replace "\nH. FOR AN OUTSIDE REVIEWER" "\nThe loader premise is <discharged>.\nH. FOR AN OUTSIDE REVIEWER" } }
  out := out ++ [("free prose: a renderer writing `The loader premise is <discharged>.` outside the lines the gate computes", ← exactly
    bracketed [page "status word \"discharg\""])]
  -- The round-16 probe in the plain-text appendix: a comparison `<` before a tag does not start a tag,
  -- so the tag after it is removed alone and the phrase it split is read whole.
  let appendixLine (line : String) : Gate := { real with render := fun r s => let p := render r s
    { p with appendix := p.appendix.replace "\nH. FOR AN OUTSIDE REVIEWER" s!"\n{line}\nH. FOR AN OUTSIDE REVIEWER" } }
  out := out ++ [("free prose: a renderer writing `If a < b, the loader premise is no longer <b>needed</b>.` outside the lines the gate computes", ← exactly
    (appendixLine "If a < b, the loader premise is no longer <b>needed</b>.") [page "status word \"no longer needed\""])]
  -- Its negative control: true prose of comparisons and arrows outside the computed lines passes
  -- (regression only: the round-16 scanner passes it too).
  out := out ++ [("free prose: a renderer writing comparisons and arrows outside the lines the gate computes passes (regression only)", ← exactly
    (appendixLine "For a < b and x -> y, p => q holds when i < n and n > 0.") [])]
  let kernelId := { real with render := fun r s => let p := render r s
    { p with summary := p.summary.replace "- The Lean kernel. " "- P_lean_kernel. " } }
  out := out ++ [("free prose: a renderer naming P_lean_kernel on the summary's kernel line", ← exactly
    kernelId [s!"{summaryPath}, outside the lines the gate computes: a literal premise id",
      s!"{summaryPath}, outside the lines the gate computes: catalog id P_lean_kernel"])]
  -- Its claim entry equals the gate's (`expectedClaimEntry`), so the page scan skips it and only
  -- the source scan refuses it.
  out := out ++ [("free prose: a quoted docstring (`refusal_complete`) gaining a status word", ← exactly
    (withLookup `Concrete.Driver.Refusals.refusal_complete fun d => { d with doc := d.doc.map ("Retired. " ++ ·) })
    ["the quoted docstring of Concrete.Driver.Refusals.refusal_complete: status word \"retire\""])]
  -- Codex's round-12 probe: a sentence attributing the loader premise to the stack theorem appended
  -- to the docstring of `ImageStackAdequate`, which a premise entry explains (round 12 exempted it).
  -- The premise section is a line check 2 computes, so only the source scan refuses it.
  out := out ++ [("free prose: the quoted docstring of `ImageStackAdequate` gaining `P_loader is proved by` the stack theorem", ← exactly
    (withLookup ``Concrete.ImageTheorem.ImageStackAdequate fun d =>
      { d with doc := d.doc.map fun doc => doc ++ " P_loader is proved by Concrete.Certificate.ImageClaim.checkedStackAdequate." })
    ["the quoted docstring of Concrete.ImageTheorem.ImageStackAdequate: a literal premise id",
      "the quoted docstring of Concrete.ImageTheorem.ImageStackAdequate: catalog id P_loader"])]
  -- Codex's round-13 probe: the same sentence as a second paragraph of that docstring, which the
  -- appendix does not print (it prints the first paragraph); the source scan reads it whole.
  out := out ++ [("free prose: the quoted docstring of `ImageStackAdequate` gaining a second paragraph naming P_loader", ← exactly
    (withLookup ``Concrete.ImageTheorem.ImageStackAdequate fun d =>
      { d with doc := d.doc.map fun doc => doc ++ "\n\nP_loader is proved by Concrete.Certificate.ImageClaim.checkedStackAdequate." })
    ["the quoted docstring of Concrete.ImageTheorem.ImageStackAdequate: a literal premise id",
      "the quoted docstring of Concrete.ImageTheorem.ImageStackAdequate: catalog id P_loader"])]
  -- Codex's round-13 probe: the summary's catalog item, which names the open premises, copied to
  -- the end of the appendix. The page scan skips the item only where it belongs on the summary
  -- (`premiseItemAt`), so the copy is refused with exactly the item's refusals. A second control
  -- moves the item before the kernel item on the summary (the page keeps its length): check 2
  -- misses it where it belongs, and the page scan refuses it where it is.
  let itemLines := expectedPremiseItem real.report
  let item := "\n".intercalate itemLines
  let itemRefusals := Premises.textRefusals item
  let itemCopied : Gate := { real with render := fun r s => let p := render r s
    { p with appendix := p.appendix ++ item ++ "\n" } }
  out := out ++ [("free prose: a renderer copying the summary's catalog item to the end of the appendix",
    !itemRefusals.isEmpty && (← exactly itemCopied (itemRefusals.map page)))]
  let moved (summary : String) : String :=
    let lines := summary.splitOn "\n"
    match (lines.findIdx? (· == trustedHeader)), (premiseItemAt lines) with
    | some h, some i =>
      "\n".intercalate (lines.take (h + 1) ++ (lines.drop i).take itemLines.length ++
        ((lines.drop (h + 1)).take (i - h - 1)) ++ lines.drop (i + itemLines.length))
    | _, _ => summary
  let itemMoved : Gate := { real with render := fun r s => let p := render r s
    { p with summary := moved p.summary } }
  out := out ++ [("free prose: a renderer moving the summary's catalog item before the kernel item",
    !itemRefusals.isEmpty && (← exactly itemMoved
      ([s!"{summaryPath} does not state the catalog premises as the gate expects: {repr (" ".intercalate itemLines)}"] ++
        itemRefusals.map fun reason => s!"{summaryPath}, outside the lines the gate computes: {reason}")))]
  -- Codex's round-12 probe: a zero-width space after the underscore of `P_loader` in the R-0754 row
  -- (the one normalizer drops it before the id scan, at the source and on the page).
  out := out ++ [("free prose: the R-0754 row of notCovered with `P_<U+200B>loader is proved by` the stack theorem", ← exactly
    (gapGate [.text "; P_\u200Bloader is proved by ", .decl ``Concrete.Certificate.ImageClaim.checkedStackAdequate])
    (gapIds ++ pageIds))]
  -- Codex's round-12 page probe: the hypotheses line of an LLVM claim, which names the printer
  -- premise's proposition (Lean's own name, skipped in its claim's entry), copied into section H,
  -- or put in place of the first claim's hypotheses line. Either way the page holds it outside an
  -- entry equal to the gate's (`withoutComputed`), so the page scan refuses it.
  let llvmShape := (pages.appendix.splitOn "\n").find?
    fun l => l.startsWith "  Hypotheses: " && (l.splitOn "P_registered_print").length > 1
  let copied (move : List String → String → List String) : Gate := { real with render := fun r s => let p := render r s
    { p with appendix := match llvmShape with
      | some line => "\n".intercalate (move (p.appendix.splitOn "\n") line)
      | none => p.appendix } }
  let intoH := copied fun lines line => lines.flatMap fun l =>
    if l == "H. FOR AN OUTSIDE REVIEWER, read first" then [line, l] else [l]
  let firstShape := copied fun lines line => match lines.findIdx? (·.startsWith "  Hypotheses: ") with
    | some i => lines.set i line
    | none => lines
  out := out ++ [("free prose: a renderer copying an LLVM claim's hypotheses line (`P_registered_print`) into section H",
    llvmShape.isSome && (← exactly intoH [page "a literal premise id"]))]
  out := out ++ [("free prose: a renderer giving the first claim an LLVM claim's hypotheses line (`P_registered_print`)",
    llvmShape.isSome && (← exactly firstShape [page "a literal premise id"]))]
  -- Check 3: a renderer adding one line too many, or one overlong line, its files committed.
  let fits := baseline.isEmpty
  let longer := { real with render := fun r s => let p := render r s; { p with summary := padded p.summary } }
  out := out ++ [("budget rejects one line too many", fits && (← run (← regenerated longer) s!"{summaryPath} has"))]
  let wider := { real with render := fun r s => let p := render r s; { p with summary := widened p.summary } }
  out := out ++ [("budget rejects one overlong line", fits && (← run (← regenerated wider) s!"{summaryPath}:1 has"))]
  -- Check 4: a claim without a docstring; a premise locating an unknown declaration.
  out := out ++ [("the docstring check rejects an undocumented claim", ← run (← regenerated
    (withLookup `Concrete.Driver.Refusals.forbids_unique fun d => { d with doc := none }))
    "Concrete.Driver.Refusals.forbids_unique has no docstring")]
  let unknownDecl := `ConcreteChecks.TrustReport.noSuchDeclaration
  out := out ++ [("the location check rejects an unknown declaration", ← run (← regenerated
    (withPremise "P_isa" fun p => { p with locations := p.locations ++ [.declaration unknownDecl] }))
    s!"catalog premise P_isa locates {unknownDecl}")]
  -- Check 5: an unknown theorem; a definition presented as a theorem; a registered theorem paired
  -- with another registered statement; a printed definition that is a theorem.
  out := out ++ [("the theorem check rejects an unknown name", ← run (← regenerated (withClaims fun c =>
      if c.theoremName == `Concrete.Driver.Refusals.not_forbids_of_ok then ⟨unknownDecl, none⟩ else c))
    s!"{unknownDecl} is not in the environment")]
  out := out ++ [("the theorem check rejects a definition presented as a theorem", ← run (← regenerated (withClaims fun c =>
      if c.theoremName == `Concrete.Driver.Refusals.not_forbids_of_ok then ⟨``Concrete.Premises.LCBOutputImage, none⟩ else c))
    s!"{``Concrete.Premises.LCBOutputImage} is not a theorem")]
  out := out ++ [("the theorem check rejects another registered statement", ← run (← regenerated (withClaims fun c =>
      if c.theoremName == ``Concrete.Slice0EndToEnd.registered_refines then
        { c with statement := some ``Concrete.Premises.Slice0DriverRefines } else c))
    "Concrete.Slice0EndToEnd.registered_refines does not prove")]
  out := out ++ [("the end-theorem check rejects a claim that is the byte root of no composed theorem's chain " ++
    "(`run_refines`)", ← run (← regenerated
      { real with report := { real.report with endTheorem := ``Concrete.Driver.run_refines } })
    s!"the end theorem {``Concrete.Driver.run_refines} is the byte root of no composed theorem's chain")]
  out := out ++ [("the definition check rejects a theorem as a printed definition", ← run (← regenerated
    { real with report := { real.report with tests := real.report.tests.map fun t =>
        if t.row == "R-0758" then { t with definitions := [equality, `Concrete.Driver.Refusals.forbids_unique] } else t } })
    "Concrete.Driver.Refusals.forbids_unique is not a definition")]
  -- Check 6: an unknown job, a missing path, a changed anchor, a commented-out anchor, a missing
  -- anchor file; the compiler re-check's command, condition and failure handling changed in the
  -- workflow, in its step or its job, after a blank line or a comment, with the files regenerated
  -- (the job's fingerprint changes too, which the staleness control below isolates); the
  -- triggers; a duplicate key; the reported guard commented out, after `#exit`, of another term,
  -- or behind a command the check does not read.
  out := out ++ [("the reference check rejects an unknown job", ← run (← regenerated
    { real with report := { real.report with tests := real.report.tests.map fun t =>
        if t.row == "rows" then { t with runs := .landing ["No such job"] } else t } })
    "CI job \"No such job\" is not in")]
  out := out ++ [("the reference check rejects a missing path", ← run (← regenerated
    { real with report := { real.report with reviewerPacket := real.report.reviewerPacket.set 0 ("no/such/path", "x") } })
    "path no/such/path does not exist")]
  out := out ++ [("the anchor check rejects a changed invocation", ← run
    { real with checkout := edited real.checkout "scripts/proofs/kernel_replay.sh" changedReplay.1 changedReplay.2 }
    "anchor text")]
  let invocation := "leancheck \"$SPATH\" --verbose"
  let commented := edited real.checkout "scripts/proofs/kernel_replay.sh" invocation s!"# {invocation}"
  out := out ++ [("the anchor check rejects a commented-out invocation", ← run { real with checkout := commented }
    "anchor text")]
  out := out ++ [("the anchor check rejects a missing anchor file", ← run
    { real with checkout := withFile real.checkout "nix/native-policy.nix" none } "anchor file nix/native-policy.nix")]
  let compilerJob := "CI job \"External re-check (compiler)\""
  let compilerRun := "run: bash scripts/proofs/external.sh compiler"
  let compilerName := "    name: External re-check (compiler)"
  let onAudit (old new : String) : Gate := { real with checkout := edited real.checkout auditWorkflow old new }
  let onWorkflow (old new : String) : Gate := { real with checkout := edited real.checkout workflow old new }
  let workflowControls : List (String × String × String × String) := [
    ("the compiler re-check's command replaced by `true`", compilerRun, "run: true", "its step has more or other"),
    ("a job condition", compilerName, compilerName ++ "\n    if: ${{ false }}", "its condition"),
    ("a step that may fail without failing", compilerRun, s!"{compilerRun}\n        continue-on-error: true",
      "its step has more or other"),
    ("a step disabled after a blank line", compilerRun, compilerRun ++ "\n\n        if: ${{ false }}",
      "its step has more or other"),
    ("a step that may fail without failing, after a blank line", compilerRun,
      s!"{compilerRun}\n\n        continue-on-error: true", "its step has more or other"),
    ("a job the audit's verdict ignores", "      - external-recheck-compiler\n", "", s!"{auditAggregate} does not need it"),
    ("a job that may fail without failing, after a comment", compilerName,
      s!"{compilerName}\n  # a comment\n    continue-on-error: true", "its key `continue-on-error`")]
  for (what, old, new, pre) in workflowControls do
    out := out ++ [(s!"the re-check binding rejects {what}", ← run (← regenerated (onAudit old new))
      s!"{compilerJob}: {pre}")]
  out := out ++ [("the workflow reader rejects a duplicate key in a job", ← run (← regenerated
    (onAudit compilerName s!"{compilerName}\n{compilerName}")) s!"{auditWorkflow}: line")]
  out := out ++ [("the trigger check rejects an audit that no longer runs on release tags", ← run (← regenerated
    (onAudit "  push:\n    tags:\n      - 'v*'\n" "")) s!"the triggers of {auditWorkflow}")]
  out := out ++ [("the re-check binding rejects an audit job as a required check", ← run (← regenerated
    { real with checkout := fun p => do
        let text ← real.checkout p
        return if p == "required-checks.txt" then text.map (· ++ "External re-check (compiler)\n") else text })
    s!"{compilerJob}: it is a required check")]
  out := out ++ [("the trigger check rejects a dropped merge-queue trigger", ← run (← regenerated
    (onWorkflow "  merge_group:\n    types: [checks_requested]\n" "")) s!"the triggers of {workflow}")]
  -- The final roots' re-check (`rootRecheckCheck`): each property the report states of its
  -- workflow, changed alone, fails only that check (the regenerated files carry the job's new
  -- fingerprint); a changed step elsewhere in its job leaves the files stale.
  let rr := real.report.rootRecheck
  let rootJob := s!"CI job {repr rr.job}"
  let rootRun := r#"            lake env lean --run scripts/proofs/final_roots.lean "$RUNNER_TEMP/final-roots.tsv""#
  let onRoots (old new : String) : Gate := { real with checkout := edited real.checkout rr.workflow old new }
  let rootControls : List (String × String × String × String) := [
    ("a dropped aarch64 leg", "          - arch: aarch64\n            runner: ubuntu-24.04-arm\n", "", "its strategy"),
    ("its command replaced by `true`", rootRun, "            true", "its step has more or other"),
    ("a dropped main-push trigger", "  push:\n    branches: [main]\n", "", s!"the triggers of {rr.workflow}"),
    ("a job condition", "    timeout-minutes: 330\n", "    timeout-minutes: 330\n    if: ${{ false }}\n", "its key `if`")]
  for (what, old, new, pre) in rootControls do
    out := out ++ [(s!"the final roots' binding rejects {what}", ← run (← regenerated (onRoots old new))
      s!"{rootJob}: {pre}")]
  let required : Checkout := fun p => do
    let text ← real.checkout p
    return if p == "required-checks.txt" then text.map (· ++ "Final roots, eight checkers (aarch64)\n") else text
  out := out ++ [("the final roots' binding rejects its job as a required check", ← run (← regenerated
    { real with checkout := required }) s!"{rootJob}: \"Final roots, eight checkers (aarch64)\" is a required check")]
  out := out ++ [("staleness rejects a changed step of the final roots' job", ← stale
    (onRoots "      - name: Report runner\n" "      - name: Report the runner\n"))]
  out := out ++ [("staleness rejects a step added to the compiler re-check's job", ← stale
    (onAudit "      - *external_restore\n      - name: Report runner"
      "      - *external_restore\n      - run: true\n      - name: Report runner"))]
  let compare := "ConcreteChecks/IndependentSpec/Compare.lean"
  let guardLine := "#guard acceptedAgree buildCorpus"
  let onCompare (new : String) : Gate := { real with checkout := edited real.checkout compare guardLine new }
  let guardControls : List (String × String × String) := [
    ("commented out", s!"-- {guardLine}", "guard `#guard"),
    ("after `#exit`", s!"#exit\n{guardLine}", "guard `#guard"),
    ("of another term", "#guard acceptedAgree (buildCorpus.take 1)", "guard `#guard"),
    ("behind a command the check does not read (`macro_rules`)",
      "macro_rules | `(#guard $_) => `(section end)\n" ++ guardLine,
      s!"guard file {compare}: the command {``Parser.Command.macro_rules}"),
    ("behind a declaration with a local attribute",
      s!"@[local simp] theorem trustReportControl : True := trivial\n{guardLine}",
      s!"guard file {compare}: a local or scoped attribute")]
  for (what, new, pre) in guardControls do
    out := out ++ [(s!"the guard check rejects the reported guard {what}", ← run (onCompare new) pre)]
  -- Check 7: a duplicate key in flake.lock (the second `rev` would be the one read).
  let some lock ← real.checkout "flake.lock" | throwError "trust report: flake.lock is missing"
  let rev := (match nixpkgsRev lock with | .ok r => r | .error _ => "")
  let original := s!"\"rev\": \"{rev}\""
  let doubled := s!"\"rev\": \"{String.ofList (List.replicate 40 '0')}\", {original}"
  let duplicated := { real with checkout := edited real.checkout "flake.lock" original doubled }
  out := out ++ [("the lock check rejects a duplicate key in flake.lock", ← (do
      try discard <| gate duplicated; pure false
      catch e => return ((← e.toMessageData.toString).splitOn "duplicate key \"rev\"").length > 1))]
  return out

/-! ## Entry points -/

/-- Check the committed files and run the controls; never writes. -/
def main : CommandElabM Unit := do
  let (pages, failures) ← liftTermElabM (gate Gate.real)
  let mut failures := failures.toArray
  for (what, ok) in ← liftTermElabM controls do
    if ok then IO.println s!"ok   control: {what}"
    else failures := failures.push s!"control failed: {what}"
  if failures.isEmpty then
    IO.println (s!"ok   {summaryPath} ({(pages.summary.splitOn "\n").length - 1} lines) and {appendixPath} " ++
      s!"({(pages.appendix.splitOn "\n").length - 1} lines) equal the generated trust report")
  else
    let joined := "\n".intercalate failures.toList
    throwError "trust report:\n{joined}"

/-- Write the generated files, then check them as `main` does. Writes nothing when the generated
files would fail a check other than staleness (the gate run on them as committed). -/
def regenerate : CommandElabM Unit := do
  let (pages, failures) ← liftTermElabM do gate (← regenerated Gate.real)
  unless failures.isEmpty do
    let joined := "\n".intercalate failures
    throwError "trust report: not written; the generated files fail:\n{joined}"
  IO.FS.writeFile summaryPath pages.summary
  IO.FS.writeFile appendixPath pages.appendix
  IO.println s!"trust report: wrote {summaryPath} and {appendixPath}; review the diff"
  main

end ConcreteChecks.TrustReport
