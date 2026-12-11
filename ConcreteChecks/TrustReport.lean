import Lean.Elab.Command
import Lean.Util.CollectAxioms
import Concrete
import ConcreteChecks.IndependentSpec.Agreement
import ConcreteChecks.IndependentSpec.Compare

/-!
# The slice-0 trust report (ROADMAP R-0763)

The report has two parts, both generated, never written by hand, and gated together
(coordinator ruling of 2026-12-11, `docs/decisions.md`):

* the summary `docs/slice0/TRUST_REPORT.txt`, at most `pageLines` lines of at most `pageColumns`
  characters: the end theorem, the trusted base in one list, the premise counts by trust class
  with the premises the end theorem's catalog scope names, what is tested only, what is not
  covered and the open issues by id. Its first line names the appendix.
* the appendix `docs/slice0/TRUST_REPORT_APPENDIX.txt`: every claim and every premise in full.

`render` prints both from what `measure` reads out of the Lean environment and the checkout;
`gate` compares the committed files with them. `scripts/checks/compiler/theorem_chain.lean`
(gate 9) runs the gate with `main`, which never writes; `scripts/checks/compiler/trust_report.lean`
regenerates both with `regenerate` and then runs the same gate.

Where each part comes from:

* **Proved.** The chain roots and driver theorems of `Concrete.Driver.chains` with their
  registered statements, the composed theorem's image step (`Concrete.Premises.composed`), the
  discharged premises (`Concrete.Premises.discharges`) and `extraClaims`. Each claim is rendered
  from its elaborated type: the type with the definitions of the statement layer
  (`statementLayer`) unfolded at its conclusion, pretty-printed canonically (`canonical`: full
  names, no open namespaces, fixed width). Its hypotheses, the conditions inside its conclusion
  and the proposition fields of its arguments are read from that expansion; its text is the first
  paragraph of its docstring; its axioms are collected from its proof term.
* **Assumed.** Exactly the catalog `Concrete.Premises.all`: each premise's id, trust class, what
  retires it, its catalog statement verbatim, and the docstrings of the declarations it locates
  and of the structure fields their definitions read.
* **Fingerprints.** Every claim, premise and named definition carries a fingerprint
  (`fingerprint`): a hash over the cone of declarations its roots reach in the `Concrete`,
  `ConcreteSpec` and `ConcreteChecks` namespaces, each declaration's type, its body (function and
  proposition definitions alike) and its constructors' types. The bodies of `subjects`, the
  compiler under proof, are not followed: a theorem about it holds of its current body by the
  kernel, and a changed compiler does not change what the statement says. A change of meaning
  anywhere else in the cone changes the fingerprint, so the committed files go stale and the
  gate fails until they are regenerated and their diff reviewed.
* **Re-checks.** Each independent checker names the workflow job and the exact step that runs it
  (`Checker.step`), the job's condition and runner, and the script lines that step's command
  runs. The gate reads the job's block in the workflow, so a step whose command is replaced, a
  changed condition, a `continue-on-error` or a changed runner fails it.
* **Trusted outside the catalog, tested only, not covered, open issues, reviewer packet** are data
  here, anchored where they report a recorded result: each `Anchor` is a file and an exact text
  that must occur in it. Every named CI job must be a line of `required-checks.txt` and every
  named path must exist. `flake.lock` must parse with no duplicate key.

Both files are plain text: the summary's budget is a fixed geometry, which Markdown reflows. The
appendix prints catalog statements verbatim, and one of them names declarations Markdown prose may
only point to (the R-0754 pointer rule of `scripts/checks/lib/doc_links.py`); that rule targets
hand-written restatements that drift, and these files are regenerated from Lean and gated.
-/

namespace ConcreteChecks.TrustReport

open Lean Elab Command Meta Concrete

/-- The summary's budget: at most `pageLines` lines of at most `pageColumns` characters (the
coordinator's ruling: about 60 lines of at most 100 columns). The appendix has no line budget; it
is wrapped at `pageColumns`. -/
def pageLines : Nat := 60
def pageColumns : Nat := 100

/-- The committed paths of the summary and the appendix. -/
def summaryPath : String := "docs/slice0/TRUST_REPORT.txt"
def appendixPath : String := "docs/slice0/TRUST_REPORT_APPENDIX.txt"

/-! ## The report's data -/

/-- A proved claim: the theorem and the Lean statement it is registered to prove, if any. -/
structure Claim where
  theoremName : Name
  statement : Option Name

/-- The theorems the registry names, with their registered statements, in page order: chain roots
and driver theorems (`Driver.chains`), the composed theorem and its image step, the discharges. -/
def registeredClaims : List Claim :=
  ((Driver.chains.flatMap fun c => [(c.root, c.rootStatement), (c.driver.1, c.driver.2)]) ++
    Premises.composed.flatMap (fun c => [(c.theoremName, c.proposition), (c.imageTheorem, c.imageStatement)]) ++
    Premises.discharges.map (fun d => (d.theoremName, d.proposition))).eraseDups.map
    fun (t, s) => ⟨t, some s⟩

/-- Proved claims no statement registry pairs with a statement: the traced LCB source-to-image
composition (the last of `Native.tracedLinks .lcb`), the refusal theorems (R-0759) and the proved
parts of the independent-semantics comparison (R-0758). -/
def extraClaims : List Claim :=
  [``Concrete.Native.lcb_tracedImage,
   `Concrete.Driver.Refusals.refusal_sound, `Concrete.Driver.Refusals.refusal_complete,
   `Concrete.Driver.Refusals.forbids_unique, `Concrete.Driver.Refusals.unsupported_refusal_primary,
   `Concrete.Driver.Refusals.not_forbids_of_ok,
   `ConcreteChecks.IndependentSpec.Agreement.decode_agrees,
   `ConcreteChecks.IndependentSpec.Agreement.run_agree,
   `ConcreteChecks.IndependentSpec.Agreement.fragment_agrees].map (⟨·, none⟩)

/-- The end theorem the summary states in full: the composed source-to-LCB theorem. -/
def endTheorem : Name := ``Concrete.Slice0EndToEnd.registered_refines

/-- The compiler under proof: definitions whose bodies a fingerprint does not follow. -/
def subjects : List Name := [``Concrete.Driver.production, ``Concrete.Driver.run]

/-- The statement layer: definitions unfolded at a claim's conclusion when it is rendered. The
registered statements and premise propositions live in `Concrete.Premises`; the composer's image
conclusion `Concrete.Chain.SourceImage` states the traced image claim. -/
def statementLayer : List Name := [`Concrete.Premises, ``Concrete.Chain.SourceImage]

/-- A file and a text that must occur in it, exactly. -/
structure Anchor where
  path : String
  text : String

/-- The workflow every CI claim of the report reads. -/
def workflow : String := ".github/workflows/lean_action_ci.yml"

/-- The workflow's triggers, which the checkers' `when` texts describe. -/
def workflowTriggers : Anchor :=
  ⟨workflow, "\non:\n  push:\n    branches: [main]\n  pull_request:\n  merge_group:\n    types: [checks_requested]\n  workflow_dispatch:\n\n"⟩

/-- The runner line every x86-64 Linux proof job of the workflow has. -/
def linuxRunner : String :=
  r#"    runs-on: ${{ ((github.event_name == 'push' || github.event_name == 'workflow_dispatch') && vars.CONCRETE_SELF_HOSTED == 'true') && fromJSON('["self-hosted","linux","x64","concrete"]') || 'ubuntu-latest' }}"#

/-- The library roots a claim can live in (`lakefile.toml`'s libraries; `ConcreteChecks` is the
library globbing `ConcreteChecks.+`). -/
def libraries : List Name := [`ConcreteSpec, `ConcreteSpecEvidence, `Concrete, `ConcreteChecks]

/-- An independent proof checker as CI runs it: the libraries it replays; the job's name (a line
of `required-checks.txt`) and key in the workflow; the job's `if:` line exactly (`none`: the job
has none and runs on every trigger); when that makes it run, in full and short; the runner line; the exact step
running it; and the script lines that step's command runs. -/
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

/-- The text of a step written one line per element. -/
def stepText (lines : List String) : String := "\n".intercalate lines

def everyTrigger : String := "every landing (pull requests, merge queue), main pushes and manual dispatch"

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
     ⟨"scripts/proofs/kernel_replay.sh", "leancheck \"$SPATH\" --verbose ConcreteSpec ConcreteSpecEvidence > \"$TMP/m.out\" 2>&1; rc=$?"⟩]⟩,
  ⟨"con-leche and nanoda (independent kernels)", "con-leche and nanoda", [`ConcreteSpec, `ConcreteSpecEvidence],
    "External re-check (spec and evidence)", "external-recheck-spec", none, everyTrigger, "every landing",
    linuxRunner,
    externalStep "Re-check spec and evidence (con-leche, nanoda)" "spec",
    [⟨"scripts/proofs/external.sh", "target=${1:-both}"⟩,
     ⟨"scripts/proofs/external.sh", "if [ \"$target\" != compiler ]; then\n  PROOF_PKG=SpecAndEvidence PROOF_ROOT_ENV=1 " ++
       "check_export ConcreteSpecEvidence spec s12:ConcreteSpec ConcreteSpec ConcreteSpecEvidence\nfi"⟩]⟩,
  ⟨"con-leche and nanoda (independent kernels)", "con-leche and nanoda", [`Concrete],
    "External re-check (compiler)", "external-recheck-compiler",
    some r#"    if: ${{ github.event_name != 'pull_request' }}"#,
    "merge queue, main pushes and manual dispatch; skipped on pull requests", "not on pull requests", linuxRunner,
    externalStep "Re-check compiler proofs (con-leche, nanoda)" "compiler",
    [⟨"scripts/proofs/external.sh", "target=${1:-both}"⟩,
     ⟨"scripts/proofs/external.sh", "if [ \"$target\" != spec ]; then\n  PROOF_PKG=Concrete PROOF_ROOT_ENV=1 " ++
       "check_export Concrete compiler s8:Concrete\nfi"⟩]⟩
]

/-- Something trusted that neither the premise catalog nor `checkers` states: a short and a full
description, the row that owns it and its anchors. -/
structure Trusted where
  what : String
  short : String
  plain : String
  owner : String
  anchors : List Anchor

def trustedOutside : List Trusted := [
  ⟨"Checkers not run", "lean4lean and comparator; every checker runs on x86-64 only",
    "lean4lean and comparator do not run yet; every checker runs on x86-64 Linux only", "R-0762", []⟩,
  ⟨"Toolchains and Nix seed", "the prebuilt Lean release, nixpkgs' LLVM, musl and macOS SDK, the bootstrap seed",
    "Lean is the prebuilt v4.35.0 release archive (fetched by `flake.nix`, installed by elan in CI); the LLVM " ++
    "tools, musl and, on aarch64-darwin, the macOS SDK (`apple-sdk_15`) the native build uses come from the " ++
    "pinned nixpkgs, possibly from its binary cache; that nixpkgs' bootstrap tools seed every Nix build; nothing " ++
    "is rebuilt from source yet", "R-0761",
    [⟨"flake.nix", "url = \"https://github.com/leanprover/lean4/releases/download/v4.35.0/"⟩,
     ⟨"nix/native-policy.nix", "llvm = pkgs.llvmPackages_21;"⟩,
     ⟨"nix/native-policy.nix", "musl = pkgs.pkgsStatic.musl;"⟩,
     ⟨"nix/native-policy.nix", "sdk = pkgs.apple-sdk_15;"⟩,
     ⟨workflow, "uses: leanprover/lean-action@v1"⟩]⟩,
  ⟨"OS model fidelity", "that the native models' process matches real OS execution",
    "that `platform.process` matches real OS execution is not a catalog premise", "R-0505",
    [⟨"Concrete/PremiseCatalog.lean",
      "fidelity of `platform.process` to real OS execution is a distinct open R-0505 obligation"⟩]⟩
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

/-- Test evidence: never counted as proof. `anchors` pin its recorded result or its scope;
`definitions` are printed in full in the appendix, with their fingerprints. -/
structure Test where
  row : String
  short : String
  plain : Inputs → String
  runs : Runs
  anchors : List Anchor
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
     ⟨"tests/manifest.tsv", "# Programs are bir:NAME, con:tests/PATH.con, or a known cli: case."⟩], []⟩,
  ⟨"R-0756", "every enumerated program up to a leaf bound, against the specification",
    fun _ => "every enumerated slice-0 program up to a leaf bound, both backends and routes, " ++
    "against the specification; no run result is recorded", .onDemand ".github/workflows/slice0-exhaustive.yml", [], []⟩,
  ⟨"R-0757", "41 compiler mutants, measured in round 8; 1 survivor (V6)",
    fun _ => "41 compiler mutants (`docs/slice0/WRONG_COMPILER.md`), verdicts measured in round 8 at `b25c56ad3` " ++
    "and not re-measured since (round 9 changed how a theorem-build kill is attributed, so they are not current " ++
    "verdicts): 21 stopped by the theorem build; 1 survivor, V6 (the LLVM trap word saturates at slot 1: a " ++
    "miscompile every check passes); 6 not stopped with no witness change; the rest stopped by the seal, " ++
    "fixtures or rows",
    .onDemand "scripts/checks/compiler/wrong_compiler.lean",
    [⟨"docs/slice0/WRONG_COMPILER.md", "Summary of the 41 mutants"⟩,
     ⟨"docs/slice0/WRONG_COMPILER.md", "| theorem build fails | 21 |"⟩,
     ⟨"docs/slice0/WRONG_COMPILER.md", "| not stopped, no witness change | 6 |"⟩,
     ⟨"docs/slice0/WRONG_COMPILER.md", "| **survivors** (every check passes, a witness changes) | 1 | V6 |"⟩,
     ⟨"docs/slice0/WRONG_COMPILER.md", "measured again, unchanged, by round 8 at\n`b25c56ad3`"⟩,
     ⟨"docs/slice0/WRONG_COMPILER.md", "so the round-8 verdicts above are not\nround-9 verdicts until a run measures them"⟩,
     ⟨"docs/slice0/WRONG_COMPILER.md", "The catalogue is not re-measured in round 10."⟩,
     ⟨"docs/slice0/WRONG_COMPILER.md", "The catalogue is not re-measured in round 11."⟩], []⟩,
  ⟨"R-0758", "the semantics equality is not proved; its accepted-file part is tested",
    fun i => s!"`{equality}` is not proved: the corpus check finds disagreements, each explained by " ++
    s!"findings F1-F6. The weaker `{acceptedEquality}` (same accepted files, exits and trap sites) is checked by " ++
    s!"`#guard`, both routes, on the {i.corpusFiles} entries of `buildCorpus`; the kernel proves whole-file " ++
    s!"agreement only on the {i.fragmentFiles} files of `fragment` (A, `fragment_agrees`). Both definitions follow",
    .landing ["Lean build"],
    [⟨"ConcreteChecks/IndependentSpec/Compare.lean", "#guard acceptedAgree buildCorpus"⟩],
    [equality, acceptedEquality]⟩,
  ⟨"R-0760", "byte-level fuzzing of the native front end",
    fun _ => "byte-level fuzzing of the native front end", .notBuilt, [], []⟩,
  ⟨"R-0746", "the ISA model against hardware", fun _ => "the ISA model against hardware", .notBuilt, [], []⟩,
  ⟨"R-0761", "toolchains rebuilt from source on two hosts",
    fun _ => "toolchains rebuilt from source, byte-identical on two hosts", .notBuilt, [], []⟩
]

/-- What no theorem and no test above covers: a short and a full description, and the issue or
row that owns it. -/
structure Gap where
  short : String
  plain : String
  owner : String

def notCovered : List Gap := [
  ⟨"the files `concrete build` writes", "the files `concrete build` writes and their native images: no " ++
    "registered image claim binds them", "ISS-0159, R-0754"⟩,
  ⟨"LLVM from source to modules", "LLVM from source to the module pair: no composed theorem", "ISS-0156"⟩,
  ⟨"the bytes the CLI reads", "the bytes the CLI reads: theorems start from a loaded `Source`; " ++
    "`Concrete.toml` refusals come first", "R-0760"⟩,
  ⟨"run-time resource exhaustion", "resource exhaustion at run time: LCB has no exhaustion observation; " ++
    "`[policy] max-stack-bytes` is not enforced", "R-0754"⟩,
  ⟨"no valid program refused; most primary spans", "that a valid program is never refused (it may stop at the " ++
    "digit limit or a backend limit), and the primary span of every refusal rule but the two of " ++
    "`unsupported_refusal_primary`", "R-0759"⟩,
  ⟨"offline kernel replay of a build", "offline replay of a build in the kernel (`concrete verify`); builds " ++
    "record no receipt", "ISS-0160, R-0743 7d.4"⟩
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
  plain : String

/-- The audit whose findings `openIssues` records. -/
def audit : String := "2026-12-11 red-team audit (agy), confirmed independently"

def openIssues : List Finding := [
  ⟨"B1", .confirmed, "LLVM trap codes wrap at 2^32-255 trap sites and launcher switch labels repeat at 2^32+1 " ++
    "sites, so under the intended LLVM interpretation `P_print` and `P_llvm_module_wf` are false there (Lean's " ++
    "`llvmBehaviors` is opaque, so the claim is about the interpretation, not a Lean theorem); reaching it from " ++
    "source takes about 4.3e9 checked additions"⟩,
  ⟨"B2", .confirmed, "no theorem binds the published `lcb.exe` or `llvm.exe` to the specification (open closure work)"⟩,
  ⟨"B3", .confirmed, "no receipt is published; replay `check` accepts contradictory tool pins (its soundness " ++
    "theorem is then vacuous) and does not pin `maxBIRSlots` to the production value"⟩,
  ⟨"B4", .hardening, "`native_trace_check.lean` checks trace consistency only and accepts replaced executables"⟩,
  ⟨"B5", .confirmed, "`[policy] max-stack-bytes` in `Concrete.toml` is accepted and ignored"⟩,
  ⟨"B6", .confirmed, "deep parenthesis nesting (or a 5 MiB comment, raised budget) makes `concrete build` abort"⟩,
  ⟨"B7", .hardening, "`CONCRETE_PUBLICATION_CONTROL=wait` widens the window `P_output_directory_exclusive` assumes away"⟩,
  ⟨"B8", .hardening, "the development CLI honors `LD_PRELOAD` and an unpinned `CONCRETE_NATIVE_POLICY`"⟩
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
  trusted : List Trusted
  tests : List Test
  notCovered : List Gap
  openIssues : List Finding
  reviewerPacket : List (String × String)

def report : Report :=
  { claims := registeredClaims ++ extraClaims, endTheorem, premises := Premises.all,
    composed := Premises.composed, subjects, checkers, trusted := trustedOutside, tests, notCovered,
    openIssues, reviewerPacket }

/-! ## Reading declarations -/

/-- A declaration as the report reads it: its universe parameters, its type, its body (a
definition's), its constructors' types (an inductive's) and its docstring. -/
structure Decl where
  levelParams : List Name
  type : Expr
  value : Option Expr
  ctors : List Expr
  doc : Option String

/-- The environment's declaration of `n`. -/
def envDecl (n : Name) : MetaM (Option Decl) := do
  let env ← getEnv
  let some info := env.find? n | return none
  let doc ← findDocString? env n
  let (value, ctors) ← match info with
    | .defnInfo d => pure (some d.value, [])
    | .inductInfo i => pure (none, ← i.ctors.mapM fun c => return (← getConstInfo c).type)
    | _ => pure (none, [])
  return some ⟨info.levelParams, info.type, value, ctors, doc⟩

/-- Whether a fingerprint follows `n`: a declaration of the project's namespaces. -/
def followed (n : Name) : Bool :=
  [`Concrete, `ConcreteSpec, `ConcreteChecks].any (·.isPrefixOf n)

/-- One declaration of a cone: its own hash and the followed declarations it names. -/
structure Node where
  hash : UInt64
  children : Array Name

/-- The node of `n`: its type, its body unless it is a subject, and its constructors' types. -/
def node (subjects : List Name) (lookup : Name → MetaM (Option Decl)) (n : Name) : MetaM (Option Node) := do
  let some d ← lookup n | return none
  let body := if subjects.contains n then [] else d.value.toList
  let exprs := d.type :: body ++ d.ctors
  let hash := exprs.foldl (fun h e => mixHash h e.hash) (hash n)
  let children := (exprs.toArray.flatMap (·.getUsedConstants)).filter followed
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

/-- Everything the report shows that the Lean side determines. -/
structure Snapshot where
  claims : List Measured
  premises : List MeasuredPremise
  definitions : List Definition
  inputs : Inputs

/-- How the gate reads Lean: declarations and a theorem's axioms. -/
structure Reader where
  lookup : Name → MetaM (Option Decl)
  axioms : Name → MetaM (List Name)

def envAxioms (n : Name) : MetaM (List Name) := do
  if (← getEnv).contains n then return ((← collectAxioms n).qsort Name.lt).toList else return []

/-- The structure fields with docstrings that the definition of `n` reads, in order. -/
def fieldsRead (lookup : Name → MetaM (Option Decl)) (n : Name) : MetaM (List Name) := do
  let some { value := some v, .. } ← lookup n | return []
  let env ← getEnv
  (v.getUsedConstants.toList.filter fun c => followed c && env.isProjectionFn c).eraseDups.filterM fun c =>
    return (← lookup c).any (·.doc.isSome)

def docOf (lookup : Name → MetaM (Option Decl)) (n : Name) : MetaM String := do
  return match ← lookup n with
    | some { doc := some d, .. } => firstParagraph d
    | _ => ""

def measure (r : Report) (reader : Reader) (inputs : Inputs) : MetaM Snapshot := do
  let cache ← IO.mkRef ({} : Std.HashMap Name (Option Node))
  let nodeOf (n : Name) : MetaM (Option Node) := do
    if let some v := (← cache.get)[n]? then return v
    let v ← node r.subjects reader.lookup n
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
    let explained ← (located ++ fields).eraseDups.mapM fun n => return (n, ← docOf reader.lookup n)
    return ⟨p, ← fingerprint nodeOf located p.statement, explained⟩
  let definitions ← (r.tests.flatMap (·.definitions)).mapM fun n => do
    let printed ← match ← reader.lookup n with
      | some { type, value := some v, .. } => do
        pure (s!"{← canonical type (pageColumns - 4)} :=\n" ++
          "\n".intercalate (indented "  " (← canonical v (pageColumns - 6))))
      | _ => pure "missing"
    return ⟨n, ← docOf reader.lookup n, printed, ← fingerprint nodeOf [n] ""⟩
  return ⟨claims, premises, definitions, inputs⟩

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

/-- The catalog ids that occur as words of `text`, in catalog order. -/
def idsIn (premises : List Premises.Premise) (text : String) : List String :=
  let words := (text.split fun c => !(c.isAlphanum || c == '_' || c == '[' || c == ']')).toList.map (·.toString)
  (premises.map (·.id)).filter words.contains

/-- The rendered report: the summary and the appendix. -/
structure Pages where
  summary : String
  appendix : String

/-- The summary page. -/
def renderSummary (r : Report) (s : Snapshot) : String :=
  let common := commonAxioms s
  let endClaim := s.claims.find? (·.claim.theoremName == r.endTheorem)
  let composed := r.composed.find? (·.theoremName == r.endTheorem)
  let imageClaim := composed.bind fun c => s.claims.find? (·.claim.theoremName == c.imageTheorem)
  let classes := [Premises.Trust.implementation, .toolchain, .environment].map fun t =>
    s!"{(r.premises.filter (·.trust == t)).length} {t.name}"
  let scopeIds := match composed with
    | some c => idsIn r.premises c.scope
    | none => []
  let openIds := (composed.map (·.openBeyond)).getD []
  let checked := r.checkers.map fun c => s!"{c.tool}: {names c.libraries} ({c.whenShort})"
  let notReplayed := unreplayed r s
  let byStanding (st : Standing) := (r.openIssues.filter (·.standing == st)).map (·.id)
  let lines :=
    [s!"SLICE 0 TRUST REPORT: summary. Every claim and premise in full: TRUST_REPORT_APPENDIX.txt"] ++
    wrap "" "" ("Generated from Lean by `scripts/checks/compiler/trust_report.lean`; do not edit. Lean " ++
      s!"`{s.inputs.leanToolchain}`, nixpkgs `{s.inputs.nixpkgsRev}`. [fingerprint]: appendix header.") ++
    ["", s!"END THEOREM, checked by the Lean kernel (axioms: {list (common.map toString)})"] ++
    (match endClaim with
      | some m => wrap "" "  " s!"{claimHead m} [{m.fingerprint}]" ++ wrap "  " "  " (sentence m.text) ++
          wrap "  " "  " (shapeText m.shape)
      | none => ["  missing"]) ++
    (match imageClaim with
      | some m => wrap "" "  " (s!"To the image: {code m.claim.theoremName} [{m.fingerprint}]. " ++ shapeText m.shape)
      | none => []) ++
    wrap "" "  " (s!"Also proved ({s.claims.length} theorems in all, appendix A): " ++
      ", ".intercalate ((s.claims.filter fun m => m.claim.theoremName != r.endTheorem &&
        some m.claim.theoremName != imageClaim.map (·.claim.theoremName)).map
        fun m => m.claim.theoremName.components.getLast!.toString) ++ ".") ++
    ["", "TRUSTED BASE (appendix B to D)"] ++
    wrap "- " "  " (s!"The Lean kernel (`P_lean_kernel`). Independent re-checks: " ++
      "; ".intercalate checked ++
      (if notReplayed.isEmpty then "" else s!"; nothing re-checks {names notReplayed}") ++ ".") ++
    wrap "- " "  " (s!"{r.premises.length} catalog premises ({", ".intercalate classes}). The end theorem's " ++
      s!"catalog scope (`Concrete.Premises.composed`) cites {list (scopeIds.map (s!"`{·}`"))}; the image " ++
      s!"step leaves {openIds.length} open.") ++
    r.trusted.flatMap (fun t => wrap s!"- {t.what}: " "  " s!"{t.short} ({t.owner}).") ++
    ["", "TESTED ONLY (tests, never proofs; appendix E)"] ++
    r.tests.flatMap (fun t => wrap s!"- {t.row}: " "  " s!"{t.short}; {runsShort t.runs}.") ++
    ["", "NOT COVERED by a theorem or a test (appendix F)"] ++
    wrap "" "" ("; ".intercalate (r.notCovered.map fun g => s!"{g.short} ({g.owner})") ++ ".") ++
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
    [""] ++ wrap "- " "  " s!"{premiseEntry p} [{mp.fingerprint}], retired by {p.retiredBy}" ++
      wrap "  " "  " (sentence p.statement) ++
      wrap "  " "  " s!"Locates: {list (p.locations.map (·.render))}." ++
      mp.explained.flatMap fun (n, doc) =>
        wrap "  " "    " s!"{code n}: {if doc.isEmpty then "(no docstring)" else sentence doc}"
  let checked := r.checkers.flatMap fun c =>
    let others := libraries.filter (!c.libraries.contains ·)
    wrap "- " "  " (s!"{c.name}: replays {names c.libraries}, not {names others}; CI job \"{c.job}\" " ++
      s!"(`{c.key}`), {c.when}, x86-64 Linux. Its step:") ++ indented "  " c.step ++
      wrap "  " "  " s!"which runs, in {", ".intercalate (c.anchors.map (·.path)).eraseDups}: {"; ".intercalate (c.anchors.map fun a => s!"`{(a.text.splitOn "\n").map (·.trimAscii.toString) |> " ".intercalate}`")}."
  let notReplayed := unreplayed r s
  let defs (ns : List Name) := (s.definitions.filter (ns.contains ·.name)).flatMap fun d =>
    wrap "  " "  " s!"{code d.name} [{d.fingerprint}]: {sentence d.text}" ++ indented "    " d.printed
  let lines :=
    ["SLICE 0 TRUST REPORT: appendix to TRUST_REPORT.txt, every claim and premise in full"] ++
    wrap "" "" ("Generated from Lean by `scripts/checks/compiler/trust_report.lean` " ++
      "(`ConcreteChecks/TrustReport.lean`) with the summary and gated with it; do not edit.") ++
    wrap "" "" ("[fingerprint]: twelve hex digits of a hash over every declaration the item's statement " ++
      s!"reaches in the project's namespaces (types, definition bodies, constructors), but the bodies of the " ++
      s!"compiler under proof ({names r.subjects}); a change of meaning there makes these files stale.") ++
    ["", "A. PROVED, checked by the Lean kernel"] ++
    wrap "" "" ("Text: the theorem's docstring. Statement: its type, the definitions of " ++
      s!"{names statementLayer} unfolded at its conclusion, printed with full names. Hypotheses: its " ++
      "proposition binders (`=` an equation), named. Every theorem below depends on exactly these axioms " ++
      s!"unless its entry says otherwise: {if common.isEmpty then "none" else names common}.") ++
    proved ++
    ["", "B. ASSUMED: the premise catalog `Concrete/PremiseCatalog.lean`"] ++
    wrap "" "" ("Each premise: id (trust class), what retires it, its statement verbatim, what it locates, " ++
      "and the docstrings of those declarations and of the structure fields their definitions read.") ++
    assumed ++
    ["", "C. RE-CHECKED by independent proof checkers (libraries replayed, libraries not)"] ++ checked ++
    (if notReplayed.isEmpty then [] else
      wrap "- " "  " s!"No independent checker replays the claims of {names notReplayed}: only the build's own kernel checks them.") ++
    ["", "D. TRUSTED outside the catalog"] ++
    r.trusted.flatMap (fun t => wrap s!"- {t.what}: " "  " s!"{t.plain} ({t.owner}).") ++
    ["", "E. TESTED only (tests, never proofs)"] ++
    r.tests.flatMap (fun t => wrap s!"- {t.row}: " "  " s!"{t.plain s.inputs}; {runsText t.runs}." ++
      defs (t.definitions)) ++
    ["", "F. NOT COVERED by a theorem or a test above"] ++
    r.notCovered.flatMap (fun g => wrap "- " "  " s!"{g.plain} ({g.owner}).") ++
    [""] ++ wrap "" "" s!"G. KNOWN OPEN ISSUES: the {audit}; recorded, not fixed" ++
    r.openIssues.flatMap (fun f => wrap s!"- {f.id} ({f.standing.name}): " "  " s!"{f.plain}.") ++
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

def Gate.real : Gate :=
  ⟨ConcreteChecks.TrustReport.report, ⟨envDecl, envAxioms⟩, ConcreteChecks.TrustReport.render, realCheckout⟩

/-- The text's words joined by single spaces, so an entry wrapped across lines is found. -/
def flat (page : String) : String :=
  " ".intercalate ((page.split Char.isWhitespace).toList.map (·.toString) |>.filter (· ≠ ""))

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

/-- The lines of the job `key` of a workflow: from its key line to the next line indented less
than a job's fields (another job, a comment between jobs, or a top-level key). -/
def jobBlock (workflowText key : String) : Option (List String) :=
  let lines := workflowText.splitOn "\n"
  match lines.findIdx? (· == s!"  {key}:") with
  | none => none
  | some i => some ((lines.drop (i + 1)).takeWhile fun l => l.isEmpty || l.startsWith "    ")

/-- Check 6 for one checker: its job exists under its name, with exactly its condition, its runner
and no `continue-on-error`, and runs its step exactly once, with nothing added to the step. -/
def checkerCheck (workflowText : String) (c : Checker) : List String :=
  match jobBlock workflowText c.key with
  | none => [s!"CI job {repr c.job}: no job {c.key} in {workflow}"]
  | some block =>
    let text := "\n".intercalate block
    let conditions := block.filter (·.startsWith "    if:")
    let after := (text.splitOn c.step).drop 1
    (if block.contains s!"    name: {c.job}" then [] else [s!"CI job {repr c.job}: job {c.key} has another name"]) ++
    (if conditions == c.condition.toList then [] else
      [s!"CI job {repr c.job}: its condition is {repr conditions}, the report states {repr c.condition.toList}"]) ++
    (if block.contains c.runner then [] else [s!"CI job {repr c.job}: its runner is not the one the report states"]) ++
    (if block.any (·.startsWith "    continue-on-error") then [s!"CI job {repr c.job}: it may fail without failing"] else []) ++
    (match after with
      | [rest] =>
        if rest.isEmpty || rest == "\n" || rest.startsWith "\n\n" || rest.startsWith "\n      - " then [] else
          [s!"CI job {repr c.job}: its step has more than the report states"]
      | [] => [s!"CI job {repr c.job}: its step running the re-check does not occur exactly"]
      | _ => [s!"CI job {repr c.job}: its step occurs more than once"])

/-- The gate: the generated report and every failure. It fails when

1. a committed file (summary or appendix) differs from the generated one (staleness: a changed
   statement, docstring, catalog entry, fingerprint or axiom set causes it); a failure of this
   check starts with `stale:`;
2. a catalog premise has no entry (`premiseEntry`) in the committed appendix;
3. the committed summary exceeds `pageLines` lines or a line of it `pageColumns` characters;
4. a claimed theorem has no docstring, or a catalog premise locates a declaration the
   environment does not have;
5. a claimed theorem is not a theorem of the environment, or a registered one does not conclude its
   registered statement; the end theorem is not a claim; a definition a test prints or a subject
   is not a definition;
6. a CI job the report names is not a line of `required-checks.txt`, a checker's job does not run
   its step exactly as stated (`checkerCheck`), a path the report names does not exist, or an
   anchor's text does not occur in its file;
7. `flake.lock` does not parse, has a duplicate key or has no nixpkgs revision.

Each run has its own heartbeat budget (`withCurrHeartbeats`), so the controls' many runs do not
exhaust one command's. -/
def gate (g : Gate) : TermElabM (Pages × List String) := withCurrHeartbeats do
  let r := g.report
  let read (path : String) : TermElabM String := do
    match ← g.checkout path with
    | some text => return text
    | none => throwError "trust report: {path} is missing"
  -- Check 7.
  let inputs : Inputs := {
    leanToolchain := (← read "lean-toolchain").trimAscii.toString
    nixpkgsRev := ← match nixpkgsRev (← read "flake.lock") with
      | .ok rev => pure rev
      | .error e => throwError "trust report: flake.lock: {e}"
    corpusFiles := ConcreteChecks.IndependentSpec.Compare.buildCorpus.length
    fragmentFiles := ConcreteChecks.IndependentSpec.Agreement.fragment.length }
  let snap ← measure r g.reader inputs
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
  if let some committed := committedPages.lookup appendixPath then
    let text := flat committed
    for p in r.premises do
      unless (text.splitOn (premiseEntry p)).length > 1 do
        failures := failures.push s!"catalog premise {p.id} is missing from {appendixPath}"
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
  for d in r.tests.flatMap (·.definitions) ++ r.subjects do
    unless (match env.find? d with | some (.defnInfo _) => true | _ => false) do
      failures := failures.push s!"{d} is not a definition"
  -- Check 6.
  let required := ((← read "required-checks.txt").splitOn "\n").filter fun l => !l.isEmpty && !l.startsWith "#"
  let jobs := r.checkers.map (·.job) ++ r.tests.flatMap fun t => match t.runs with
    | .landing js => js
    | _ => []
  for j in jobs do
    unless required.contains j do failures := failures.push s!"CI job {repr j} is not in required-checks.txt"
  match ← g.checkout workflow with
  | none => failures := failures.push s!"{workflow} does not exist"
  | some text => for c in r.checkers do failures := failures ++ (checkerCheck text c).toArray
  let paths := r.tests.filterMap (fun t => match t.runs with
    | .onDemand path => some path
    | _ => none) ++ r.reviewerPacket.map (·.1)
  for p in paths do
    if (← g.checkout p).isNone then failures := failures.push s!"path {p} does not exist"
  let anchors := workflowTriggers :: r.checkers.flatMap (·.anchors) ++ r.trusted.flatMap (·.anchors) ++
    r.tests.flatMap (·.anchors)
  for path in (anchors.map (·.path)).eraseDups do
    match ← g.checkout path with
    | none => failures := failures.push s!"anchor file {path} does not exist"
    | some body =>
      for a in anchors.filter (·.path == path) do
        unless (body.splitOn a.text).length > 1 do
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

/-- The same, under its lambdas, with the body replaced by `True`. -/
partial def trivialBody : Expr → Expr
  | .lam n t b bi => .lam n t (trivialBody b) bi
  | _ => mkConst ``True

/-- The leanchecker invocation and the same invocation without `ConcreteSpecEvidence`. -/
def changedReplay : String × String :=
  ("--verbose ConcreteSpec ConcreteSpecEvidence >", "--verbose ConcreteSpec >")

/-- The names an LCB image claim must list: its handoff and premises, and its launch and run
conditions. -/
def imageNames : List String :=
  [s!"`{``Concrete.Premises.RegistryLCBPremises}`", s!"`{``Concrete.ImageTheorem.LaunchReady}`",
   s!"`{``Concrete.ImageTheorem.RunReady}`"]

/-- Each control: a name and whether its gate run produced exactly the failures it must. Every
control runs the whole gate (`gate`), so dropping a check from it makes its control fail. -/
def controls : TermElabM (List (String × Bool)) := do
  let real := Gate.real
  let (pages, baseline) ← gate real
  let run (g : Gate) (pre : String) : TermElabM Bool := return onlyFailure pre (← gate g).2
  let stale (g : Gate) : TermElabM Bool := return onlyStale (← gate g).2
  let withLookup (n : Name) (change : Decl → Decl) : Gate := { real with reader := { real.reader with lookup := override n change } }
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
  out := out ++ [("staleness rejects a changed function a statement reaches (`Compare.verdict`)", ← stale
    (withLookup `ConcreteChecks.IndependentSpec.Compare.verdict fun d => { d with value := d.value.map trivialBody }))]
  out := out ++ [("staleness rejects a changed registered statement (`Slice0SourceToLCB`)", ← stale
    (withLookup ``Concrete.Premises.Slice0SourceToLCB fun d => { d with value := d.value.map weakenBody }))]
  out := out ++ [("staleness rejects a changed definition a statement reaches (`SourceLCBRefines`)", ← stale
    (withLookup ``Concrete.Slice0EndToEnd.SourceLCBRefines fun d => { d with value := d.value.map weakenBody }))]
  out := out ++ [("staleness rejects a weakened unregistered claim (`unsupported_refusal_primary`)", ← stale
    (withLookup `Concrete.Driver.Refusals.unsupported_refusal_primary fun d => { d with type := mkConst ``True }))]
  out := out ++ [("staleness rejects a changed docstring (`refusal_complete`)", ← stale
    (withLookup `Concrete.Driver.Refusals.refusal_complete fun d => { d with doc := some "Reworded." }))]
  out := out ++ [("staleness rejects a changed field docstring a premise explains (`stderrAndExitAvailable`)", ← stale
    (withLookup ``Concrete.ImageTheorem.NativeModels.stderrAndExitAvailable fun d => { d with doc := some "Reworded." }))]
  out := out ++ [("staleness rejects a changed catalog statement (`P_stderr_exit`)", ← stale
    (withPremise "P_stderr_exit" fun p => { p with statement := p.statement ++ " reworded" }))]
  out := out ++ [("staleness rejects a changed declaration a premise locates (`P_output_directory_exclusive`)", ← stale
    (withLookup ``Concrete.Premises.P_output_directory_exclusive fun d => { d with value := d.value.map weakenBody }))]
  out := out ++ [("staleness rejects a changed axiom set (`registered_refines` without `Quot.sound`)", ← stale
    { real with reader := { real.reader with axioms := fun n => do
        let axs ← envAxioms n
        return if n == endTheorem then axs.erase ``Quot.sound else axs } })]
  out := out ++ [("a changed body of the compiler under proof (`Driver.production`) leaves the files current",
    baseline.isEmpty && (← gate (withLookup ``Concrete.Driver.production fun d => { d with value := d.value.map trivialBody })).2.isEmpty)]
  -- The LCB image claims list the handoff, the premises and the launch and run conditions.
  let snap ← measure real.report real.reader { leanToolchain := "", nixpkgsRev := "", corpusFiles := 0, fragmentFiles := 0 }
  for n in [``Concrete.Slice0EndToEnd.registered_lcb_image, ``Concrete.Native.lcb_tracedImage] do
    let listed := match snap.claims.find? (·.claim.theoremName == n) with
      | some m => shapeText m.shape ++ " " ++ m.text
      | none => ""
    let wanted := imageNames ++ ["run.ran (=)", "RegistryLCBHandoffs"]
    out := out ++ [(s!"the LCB image claim {n} lists its handoff, premises, launch and run conditions and run",
      wanted.all fun w => (listed.splitOn w).length > 1)]
  -- Check 2: a renderer that omits one premise, its files committed.
  for p in real.report.premises do
    let dropping := { real with render := fun r s => render r { s with premises := s.premises.filter (·.premise.id != p.id) } }
    out := out ++ [(s!"coverage rejects an appendix without {p.id}", ← run (← regenerated dropping)
      s!"catalog premise {p.id} is missing")]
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
  out := out ++ [("the definition check rejects a theorem as a printed definition", ← run (← regenerated
    { real with report := { real.report with tests := real.report.tests.map fun t =>
        if t.row == "R-0758" then { t with definitions := [equality, `Concrete.Driver.Refusals.forbids_unique] } else t } })
    "Concrete.Driver.Refusals.forbids_unique is not a definition")]
  -- Check 6: an unknown job, a missing path, a changed anchor, a missing anchor file, and the
  -- compiler re-check's command, condition and failure handling changed in the workflow.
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
  out := out ++ [("the anchor check rejects a missing anchor file", ← run
    { real with checkout := withFile real.checkout "nix/native-policy.nix" none } "anchor file nix/native-policy.nix")]
  let compilerJob := "CI job \"External re-check (compiler)\""
  let compilerRun := "run: bash scripts/proofs/external.sh compiler"
  let compilerCondition := r#"    if: ${{ github.event_name != 'pull_request' }}"#
  let onWorkflow (old new : String) : Gate := { real with checkout := edited real.checkout workflow old new }
  out := out ++ [("the re-check binding rejects the compiler re-check's command replaced by `true`", ← run
    (onWorkflow compilerRun "run: true") s!"{compilerJob}: its step running")]
  out := out ++ [("the re-check binding rejects a changed job condition", ← run
    (onWorkflow compilerCondition r#"    if: ${{ false }}"#) s!"{compilerJob}: its condition")]
  out := out ++ [("the re-check binding rejects a step that may fail without failing", ← run
    (onWorkflow compilerRun s!"{compilerRun}\n        continue-on-error: true") s!"{compilerJob}: its step has more")]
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
