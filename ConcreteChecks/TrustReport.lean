import Lean.Elab.Command
import Lean.Util.CollectAxioms
import Concrete
import ConcreteChecks.IndependentSpec.Agreement
import ConcreteChecks.IndependentSpec.Compare

/-!
# The slice-0 trust report (ROADMAP R-0763, part 1)

The one-page report `docs/slice0/TRUST_REPORT.txt` is generated, never written by hand: `render`
prints it from what `measure` reads out of the Lean environment and the checkout, and `gate`
compares the committed page with it. `scripts/checks/compiler/theorem_chain.lean` (run by gate 9)
runs the gate with `main`, which never writes; `scripts/checks/compiler/trust_report.lean`
regenerates the page with `regenerate` and then runs the same gate.

What the page says, and where each part comes from:

* **Proved.** Every chain root and driver theorem of `Concrete.Driver.chains` with its registered
  statement, the composed theorem's image step (`Concrete.Premises.composed`), the discharged
  premises (`Concrete.Premises.discharges`), and `extraClaims`: the traced LCB source-to-image
  composition (`Concrete.Native.tracedLinks`), the refusal theorems of R-0759 and the proved parts
  of R-0758. Each claim's text is the first paragraph of the theorem's own docstring, verbatim; its
  hypotheses are the heads of its statement's proposition binders, read from the type (`=` for an
  equation); its axioms are collected from its proof term.
* **Assumed.** Exactly the catalog `Concrete.Premises.all`: each premise's id, trust class, what
  retires it and its catalog statement, verbatim.
* Every claim and premise carries a fingerprint (`fingerprint`): a hash of the canonical rendering
  (`toString` of the kernel expression) of its declarations (a claim's theorem type and registered
  statement; a premise's catalog statement and the declarations it locates) and of every
  proposition definition and proposition inductive in the `Concrete`, `ConcreteSpec` and
  `ConcreteChecks` namespaces they reach. A change of meaning there changes the fingerprint, so
  the committed page goes stale and the gate fails until the page is regenerated and its diff
  reviewed. Function definitions are not followed: a changed evaluator or compiler pass leaves the
  fingerprint as it is.
* **Trusted outside the catalog, tested only, not covered, open issues, reviewer packet** are data
  here. What a proof checker replays, which job runs it and where a test's recorded result stands
  are anchored: each `Anchor` is a file and an exact text that must occur in it, so a changed
  invocation, runner or record fails the gate until the entry is revised. Every named CI job must
  be a line of `required-checks.txt` and every named path must exist.

The page is plain text, not Markdown: one page is a fixed geometry (`pageLines` lines of at most
`pageColumns` characters), which Markdown reflows. Its premise lines are the catalog statements
verbatim, including `P_stderr_exit`'s, which names declarations that Markdown prose may only point
to (the R-0754 pointer rule of `scripts/checks/lib/doc_links.py`); that rule targets hand-written
restatements that drift, and this page is regenerated from the catalog and gated against it.
-/

namespace ConcreteChecks.TrustReport

open Lean Elab Command Meta Concrete

/-- The page budget: at most `pageLines` lines of at most `pageColumns` characters.

FINDING (R-0763's "the report fits on one page"): rendering every claim's docstring and every
catalog statement verbatim, which the round-2 review requires so that the gate detects a change of
meaning, takes 177 lines of 150 columns, about one and a half A4 pages of 6-point monospace text.
One page would need hand-written summaries, which that ruling rejects. The coordinator decides;
until then this budget bounds the page's growth. -/
def pageLines : Nat := 180
def pageColumns : Nat := 150

/-- The page's committed path. -/
def pagePath : System.FilePath := "docs/slice0/TRUST_REPORT.txt"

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

/-- A file and a text that must occur in it, exactly. -/
structure Anchor where
  path : String
  text : String

/-- The runner line every x86-64 Linux proof job of `.github/workflows/lean_action_ci.yml` has. -/
def linuxRunner : String :=
  "runs-on: ${{ ((github.event_name == 'push' || github.event_name == 'workflow_dispatch') && " ++
  "vars.CONCRETE_SELF_HOSTED == 'true') && fromJSON('[\"self-hosted\",\"linux\",\"x64\",\"concrete\"]') " ++
  "|| 'ubuntu-latest' }}"

/-- The library roots a claim can live in (`lakefile.toml`'s libraries; `ConcreteChecks` is the
library globbing `ConcreteChecks.+`). -/
def libraries : List Name := [`ConcreteSpec, `ConcreteSpecEvidence, `Concrete, `ConcreteChecks]

/-- An independent proof checker as CI runs it: the libraries it replays, the job, when the job
runs, and the anchors of its invocation and runner. -/
structure Checker where
  name : String
  libraries : List Name
  job : String
  when : String
  anchors : List Anchor

def checkers : List Checker := [
  ⟨"leanchecker (replays in Lean's kernel)", [`ConcreteSpec, `ConcreteSpecEvidence],
    "Kernel replay (leanchecker)", "every landing, x86-64 Linux",
    [⟨"scripts/proofs/kernel_replay.sh", "leancheck \"$SPATH\" --verbose ConcreteSpec ConcreteSpecEvidence"⟩,
     ⟨".github/workflows/lean_action_ci.yml",
       s!"name: Kernel replay (leanchecker)\n    needs: lean-build\n    {linuxRunner}"⟩]⟩,
  ⟨"con-leche and nanoda (independent kernels)", [`ConcreteSpec, `ConcreteSpecEvidence],
    "External re-check (spec and evidence)", "every landing, x86-64 Linux",
    [⟨"scripts/proofs/external.sh",
       "check_export ConcreteSpecEvidence spec s12:ConcreteSpec ConcreteSpec ConcreteSpecEvidence"⟩,
     ⟨".github/workflows/lean_action_ci.yml",
       s!"name: External re-check (spec and evidence)\n    needs: lean-build\n    {linuxRunner}"⟩]⟩,
  ⟨"con-leche and nanoda (independent kernels)", [`Concrete], "External re-check (compiler)",
    "merge queue only (skipped on pull requests), x86-64 Linux",
    [⟨"scripts/proofs/external.sh", "check_export Concrete compiler s8:Concrete"⟩,
     ⟨".github/workflows/lean_action_ci.yml",
       "name: External re-check (compiler)\n    if: ${{ github.event_name != 'pull_request' }}\n" ++
       s!"    needs: lean-build\n    {linuxRunner}"⟩]⟩
]

/-- Something trusted that neither the premise catalog nor `checkers` states, with the row that
owns it and its anchors. -/
structure Trusted where
  what : String
  plain : String
  owner : String
  anchors : List Anchor

def trustedOutside : List Trusted := [
  ⟨"Checkers not run", "lean4lean and comparator do not run yet; every checker runs on x86-64 only",
    "R-0762", []⟩,
  ⟨"Toolchains and Nix seed", "Lean is the prebuilt v4.35.0 release archive (fetched by `flake.nix`, " ++
    "installed by elan in CI); the LLVM tools and musl the native build uses come from the pinned nixpkgs, " ++
    "possibly from its binary cache; that nixpkgs' bootstrap tools seed every Nix build; nothing is rebuilt from " ++
    "source yet", "R-0761",
    [⟨"flake.nix", "url = \"https://github.com/leanprover/lean4/releases/download/v4.35.0/"⟩,
     ⟨"nix/native-policy.nix", "llvm = pkgs.llvmPackages_21;"⟩,
     ⟨"nix/native-policy.nix", "musl = pkgs.pkgsStatic.musl;"⟩,
     ⟨".github/workflows/lean_action_ci.yml", "uses: leanprover/lean-action@v1"⟩]⟩,
  ⟨"OS model fidelity", "that `platform.process` matches real OS execution is not a catalog premise",
    "R-0505", [⟨"Concrete/PremiseCatalog.lean",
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

/-- Test evidence: never counted as proof. `anchors` pin its recorded result or its scope. -/
structure Test where
  row : String
  plain : Inputs → String
  runs : Runs
  anchors : List Anchor

/-- The definition the R-0758 equality would be, and the tested weaker statement. -/
def equality : Name := `ConcreteChecks.IndependentSpec.Compare.Equivalent
def acceptedEquality : Name := `ConcreteChecks.IndependentSpec.Compare.AcceptedEquivalent

def tests : List Test := [
  ⟨"rows", fun _ => "every row of `tests/manifest.tsv` (`bir:`, `con:` and `cli:` programs) gets its expected exit, " ++
    "trap, refusal or CLI diagnostic; a row expecting no exit or trap is emitted, not run",
    .landing ["Tests (x86-64, rows)", "Tests (aarch64-macos, rows)"],
    [⟨"scripts/checks/compiler/tests.sh", "case \"$expect\" in \"exit \"*|\"trap \"*) form=runs ;; *) form=emit-only ;; esac"⟩,
     ⟨"tests/manifest.tsv", "# Programs are bir:NAME, con:tests/PATH.con, or a known cli: case."⟩]⟩,
  ⟨"R-0756", fun _ => "every enumerated slice-0 program up to a leaf bound, both backends and routes, " ++
    "against the specification; no run result is recorded", .onDemand ".github/workflows/slice0-exhaustive.yml", []⟩,
  ⟨"R-0757", fun _ => "41 compiler mutants (round 11, `docs/slice0/WRONG_COMPILER.md`): 21 stopped by the theorem " ++
    "build; 1 survivor, V6 (the LLVM trap word saturates at slot 1: a miscompile every check passes); 6 not " ++
    "stopped with no witness change; the rest stopped by the seal, fixtures or rows",
    .onDemand "scripts/checks/compiler/wrong_compiler.lean",
    [⟨"docs/slice0/WRONG_COMPILER.md", "Summary of the 41 mutants"⟩,
     ⟨"docs/slice0/WRONG_COMPILER.md", "| theorem build fails | 21 |"⟩,
     ⟨"docs/slice0/WRONG_COMPILER.md", "| not stopped, no witness change | 6 |"⟩,
     ⟨"docs/slice0/WRONG_COMPILER.md", "| **survivors** (every check passes, a witness changes) | 1 | V6 |"⟩]⟩,
  ⟨"R-0758", fun i => s!"`{equality}` is not proved: the corpus check finds disagreements, each explained by " ++
    s!"findings F1-F6. The weaker `{acceptedEquality}` (same accepted files, exits and trap sites) is checked by " ++
    s!"`#guard`, both routes, on the {i.corpusFiles} entries of `buildCorpus`; the kernel proves whole-file " ++
    s!"agreement only on the {i.fragmentFiles} files of `fragment` (above)", .landing ["Lean build"],
    [⟨"ConcreteChecks/IndependentSpec/Compare.lean", "#guard acceptedAgree buildCorpus"⟩]⟩,
  ⟨"R-0760", fun _ => "byte-level fuzzing of the native front end", .notBuilt, []⟩,
  ⟨"R-0746", fun _ => "the ISA model against hardware", .notBuilt, []⟩,
  ⟨"R-0761", fun _ => "toolchains rebuilt from source, byte-identical on two hosts", .notBuilt, []⟩
]

/-- What no theorem and no test above covers, with the issue or row that owns it. -/
def notCovered : List (String × String) := [
  ("the files `concrete build` writes and their native images: no registered image claim binds them",
    "ISS-0159, R-0754"),
  ("LLVM from source to the module pair: no composed theorem", "ISS-0156"),
  ("the bytes the CLI reads: theorems start from a loaded `Source`; `Concrete.toml` refusals come first",
    "R-0760"),
  ("resource exhaustion at run time: LCB has no exhaustion observation; `[policy] max-stack-bytes` is not enforced",
    "R-0754"),
  ("that a valid program is never refused (it may stop at the digit limit or a backend limit), and the primary " ++
    "span of every refusal rule but the two above", "R-0759"),
  ("offline replay of a build in the kernel (`concrete verify`); builds record no receipt",
    "ISS-0160, R-0743 7d.4")
]

/-- An audit finding's standing after the coordinator's confirmation. -/
inductive Standing where
  /-- Confirmed: a defect or an open gap of the stated guarantee. -/
  | confirmed
  /-- Confirmed behavior within a documented scope or premise: hardening, not a broken guarantee. -/
  | hardening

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
    "sites, so `P_print` and `P_llvm_module_wf` are false there (reaching it from source takes about 4.3e9 checked " ++
    "additions)"⟩,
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
  premises : List Premises.Premise
  checkers : List Checker
  trusted : List Trusted
  tests : List Test
  notCovered : List (String × String)
  openIssues : List Finding
  reviewerPacket : List (String × String)
  equality : Name
  acceptedEquality : Name

def report : Report :=
  { claims := registeredClaims ++ extraClaims, premises := Premises.all, checkers, trusted := trustedOutside,
    tests, notCovered, openIssues, reviewerPacket, equality, acceptedEquality }

/-! ## Measuring the Lean side -/

/-- A declaration as a fingerprint reads it: its type; the body of a proposition definition or the
constructor types of a proposition inductive (`meaning`, empty otherwise); its docstring. -/
structure Decl where
  type : Expr
  meaning : List Expr
  doc : Option String

/-- The environment's declaration of `n`. -/
def envDecl (n : Name) : MetaM (Option Decl) := do
  let env ← getEnv
  let some info := env.find? n | return none
  let doc ← findDocString? env n
  let former ← try isPropFormerType info.type catch _ => pure false
  let meaning ← if !former then pure [] else match info with
    | .defnInfo d => pure [d.value]
    | .inductInfo i => i.ctors.mapM fun c => return (← getConstInfo c).type
    | _ => pure []
  return some ⟨info.type, meaning, doc⟩

/-- Whether a fingerprint follows `n`: a declaration of the project's namespaces. -/
def followed (n : Name) : Bool :=
  [`Concrete, `ConcreteSpec, `ConcreteChecks].any (·.isPrefixOf n)

private def hex (h : UInt64) : String :=
  let digits := Nat.toDigits 16 h.toNat
  String.ofList (List.replicate (16 - digits.length) '0' ++ digits)

/-- The fingerprint of `roots` and `text`: a hash of `text`, of each root's canonical rendering
(type and meaning) and of every proposition definition or inductive of the project's namespaces
they reach, in name order. A root that `lookup` does not find renders as missing. -/
def fingerprint (lookup : Name → MetaM (Option Decl)) (roots : List Name) (text : String) :
    MetaM String := do
  let mut seen : NameSet := {}
  let mut work := roots
  let mut rendered : Array (Name × String) := #[]
  let mut fuel := 100000
  while fuel > 0 do
    fuel := fuel - 1
    match work with
    | [] => break
    | n :: rest =>
      work := rest
      if seen.contains n then continue
      seen := seen.insert n
      match ← lookup n with
      | none => rendered := rendered.push (n, "missing")
      | some d =>
        rendered := rendered.push (n, String.intercalate "\n" (toString d.type :: d.meaning.map toString))
        for c in (d.type :: d.meaning).flatMap (·.getUsedConstants.toList) do
          if followed c && !seen.contains c then
            if let some e ← lookup c then
              unless e.meaning.isEmpty do work := work ++ [c]
  let parts := (rendered.qsort (fun a b => Name.lt a.1 b.1)).toList.map fun (n, s) => s!"{n}\n{s}"
  return String.ofList ((hex (String.intercalate "\n\u0000\n" (text :: parts)).hash).toList.take 12)

/-- The proposition binders of `type`, its reducible definitions unfolded, by head: `=` for an
equation, `¬` for a negation, `∈` for a membership, `→` for an implication or universal statement,
else the head's name. -/
def hypotheses (type : Expr) : MetaM (List String) :=
  withReducible <| forallTelescopeReducing type fun xs _ => do
    let mut out := []
    for x in xs do
      let t ← inferType x
      if ← isProp t then
        out := out ++ [match t.getAppFn with
          | .const ``Eq _ => "="
          | .const ``Not _ => "¬"
          | .const ``Membership.mem _ => "∈"
          | .const n _ => s!"`{n}`"
          | .forallE .. => "→"
          | _ => "a local proposition"]
    return out

/-- The first paragraph of a docstring, its whitespace collapsed. -/
def firstParagraph (doc : String) : String :=
  let para := (doc.splitOn "\n\n").headD ""
  " ".intercalate ((para.split Char.isWhitespace).toList.map (·.toString) |>.filter (· ≠ ""))

/-- A claim as the page shows it. -/
structure Measured where
  claim : Claim
  /-- The root of the module declaring the theorem: its library. -/
  library : Name
  text : String
  hypotheses : List String
  fingerprint : String
  axioms : List Name

/-- What the page shows of one claim, measured through `lookup`; the axioms are collected from the
environment's proof term. -/
def measureClaim (lookup : Name → MetaM (Option Decl)) (c : Claim) : MetaM Measured := do
  let roots := c.theoremName :: c.statement.toList
  let decl ← lookup c.theoremName
  let text := firstParagraph ((decl.bind (·.doc)).getD "")
  let hyps ← match decl with
    | some d => hypotheses d.type
    | none => pure []
  let env ← getEnv
  let axioms ← if env.contains c.theoremName then
      pure ((← collectAxioms c.theoremName).qsort Name.lt).toList else pure []
  let library := match env.getModuleIdxFor? c.theoremName with
    | some i => (env.header.moduleNames[i.toNat]?.getD .anonymous).getRoot
    | none => .anonymous
  return ⟨c, library, text, hyps, ← fingerprint lookup roots "", axioms⟩

/-- The declarations a premise's catalog entry locates. -/
def locatedDeclarations (p : Premises.Premise) : List Name :=
  p.locations.filterMap (fun | .declaration n => some n | _ => none) ++ p.stageProposition.toList

/-- Everything the page shows that the Lean side determines. -/
structure Snapshot where
  claims : List Measured
  premises : List (Premises.Premise × String)
  inputs : Inputs

def measure (r : Report) (lookup : Name → MetaM (Option Decl)) (inputs : Inputs) : MetaM Snapshot := do
  let claims ← r.claims.mapM (measureClaim lookup)
  let premises ← r.premises.mapM fun p => return (p, ← fingerprint lookup (locatedDeclarations p) p.statement)
  return ⟨claims, premises, inputs⟩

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

/-- How a premise is named on the page; the gate's coverage check looks for exactly this. -/
def premiseEntry (p : Premises.Premise) : String := s!"`{p.id}` ({p.trust.name})"

/-- `text` ending in one full stop. -/
def sentence (text : String) : String := if text.endsWith "." then text else text ++ "."

private def code (n : Name) : String := s!"`{n}`"

private def names (xs : List Name) : String := ", ".intercalate (xs.map toString)

private def runsText : Runs → String
  | .landing jobs => s!"every landing, CI {", ".intercalate (jobs.map fun j => s!"\"{j}\"")}"
  | .onDemand path => s!"on demand (`{path}`)"
  | .notBuilt => "not on main yet"

/-- The libraries of claims that no checker replays. -/
def unreplayed (r : Report) (s : Snapshot) : List Name :=
  (s.claims.map (·.library)).eraseDups.filter fun l => !r.checkers.any (·.libraries.contains l)

/-- The axiom set most claims share (the first such in page order), which the page states once. -/
def commonAxioms (s : Snapshot) : List Name :=
  let sets := (s.claims.map (·.axioms)).eraseDups
  let count (a : List Name) := (s.claims.filter (·.axioms == a)).length
  sets.foldl (init := sets.headD []) fun best a => if count a > count best then a else best

/-- The page. -/
def render (r : Report) (s : Snapshot) : String :=
  let common := commonAxioms s
  let proved := s.claims.flatMap fun m =>
    let head := match m.claim.statement with
      | some st => s!"{code m.claim.theoremName} : {code st}"
      | none => code m.claim.theoremName
    let hyps := if m.hypotheses.isEmpty then "none" else ", ".intercalate m.hypotheses
    let axs := if m.axioms == common then "" else
      s!" Axioms: {if m.axioms.isEmpty then "none" else names m.axioms}."
    wrap "- " "  " s!"{head} [{m.fingerprint}] {sentence m.text} Hypotheses: {hyps}.{axs}"
  let assumed := (s.premises.map (·.1.retiredBy)).eraseDups.flatMap fun owner =>
    wrap s!"- {owner}: " "  " (" ".intercalate ((s.premises.filter (·.1.retiredBy == owner)).map fun (p, fp) =>
      s!"{premiseEntry p} [{fp}]: {sentence p.statement}"))
  let checked := r.checkers.flatMap fun c =>
    let others := libraries.filter (!c.libraries.contains ·)
    wrap "- " "  " s!"{c.name}: {names c.libraries}, not {names others}; CI \"{c.job}\", {c.when}."
  let notReplayed := unreplayed r s
  let trusted := r.trusted.flatMap fun t => wrap s!"- {t.what}: " "  " s!"{t.plain} ({t.owner})."
  let lines :=
    ["SLICE 0 TRUST REPORT"] ++
    wrap "" "" ("Generated from the Lean registry and premise catalog by `scripts/checks/compiler/trust_report.lean` " ++
      s!"(`ConcreteChecks/TrustReport.lean`); do not edit. Lean `{s.inputs.leanToolchain}`, nixpkgs " ++
      s!"`{s.inputs.nixpkgsRev}`. [fingerprint]: a hash of the item's Lean statement and of every proposition " ++
      "definition it reaches; a change of meaning there changes it.") ++
    ["", "PROVED, checked by the Lean kernel. Text: the theorem's docstring. Hypotheses: its type's proposition binders (`=` an equation)."] ++
    wrap "" "" (s!"Every theorem below depends on exactly these axioms unless its entry says otherwise: " ++
      s!"{if common.isEmpty then "none" else names common}.") ++
    proved ++
    ["", "ASSUMED: the premise catalog `Concrete/PremiseCatalog.lean`, by what retires each premise; id (trust class), statement verbatim"] ++
    assumed ++
    ["", "RE-CHECKED by independent proof checkers (libraries replayed, libraries not)"] ++ checked ++
    (if notReplayed.isEmpty then [] else
      wrap "- " "  " s!"No independent checker replays the claims of {names notReplayed}: only the build's own kernel checks them.") ++
    ["", "TRUSTED outside the catalog"] ++ trusted ++
    ["", "TESTED only (tests, never proofs)"] ++
    r.tests.flatMap (fun t => wrap s!"- {t.row}: " "  " s!"{t.plain s.inputs}; {runsText t.runs}.") ++
    ["", "NOT COVERED by a theorem or a test above"] ++
    r.notCovered.flatMap (fun (what, owner) => wrap "- " "  " s!"{what} ({owner}).") ++
    ["", s!"KNOWN OPEN ISSUES: the {audit}; recorded, not fixed"] ++
    r.openIssues.flatMap (fun f => wrap s!"- {f.id} ({f.standing.name}): " "  " s!"{f.plain}.") ++
    ["", "FOR AN OUTSIDE REVIEWER, read first"] ++
    wrap "" "" ("This page, then " ++ "; ".intercalate
      (r.reviewerPacket.zipIdx.map fun ((path, why), n) => s!"({n + 1}) `{path}`: {why}") ++ ".")
  "\n".intercalate lines ++ "\n"

/-! ## The gate -/

/-- What the gate reads from the checkout: a file's text, or `none` when it is absent. -/
abbrev Checkout := String → IO (Option String)

def realCheckout : Checkout := fun path => do
  if ← System.FilePath.pathExists path then return some (← IO.FS.readFile path) else return none

/-- One run of the gate: the report's data, how declarations are read, how the page is rendered,
and the checkout. -/
structure Gate where
  report : Report
  lookup : Name → MetaM (Option Decl)
  render : Report → Snapshot → String
  checkout : Checkout

def Gate.real : Gate :=
  ⟨ConcreteChecks.TrustReport.report, envDecl, ConcreteChecks.TrustReport.render, realCheckout⟩

/-- The page's words joined by single spaces, so an entry wrapped across lines is found. -/
def flat (page : String) : String :=
  " ".intercalate ((page.split Char.isWhitespace).toList.map (·.toString) |>.filter (· ≠ ""))

private def nixpkgsRev (lock : String) : Except String String := do
  let json ← Json.parse lock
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

/-- The gate: the generated page and every failure. It fails when

1. the committed page differs from the generated one (staleness, which a change of any rendered
   statement, docstring, catalog entry, fingerprint or axiom set causes);
2. a catalog premise has no entry (`premiseEntry`) on the committed page;
3. the committed page exceeds one page (`pageLines` lines of at most `pageColumns` characters);
4. a claimed theorem has no docstring, or a catalog premise locates a declaration the
   environment does not have;
5. a claimed theorem is not a theorem of the environment, or a registered one does not conclude its
   registered statement; `equality` or `acceptedEquality` is not a definition;
6. a CI job the page names is not a line of `required-checks.txt`, a path it names does not exist,
   or an anchor's text does not occur in its file. -/
def gate (g : Gate) : TermElabM (String × List String) := do
  let r := g.report
  let read (path : String) : TermElabM String := do
    match ← g.checkout path with
    | some text => return text
    | none => throwError "trust report: {path} is missing"
  let inputs : Inputs := {
    leanToolchain := (← read "lean-toolchain").trimAscii.toString
    nixpkgsRev := ← match nixpkgsRev (← read "flake.lock") with
      | .ok rev => pure rev
      | .error e => throwError "trust report: flake.lock: {e}"
    corpusFiles := ConcreteChecks.IndependentSpec.Compare.buildCorpus.length
    fragmentFiles := ConcreteChecks.IndependentSpec.Agreement.fragment.length }
  let snap ← measure r g.lookup inputs
  let page := g.render r snap
  let mut failures : Array String := #[]
  -- Check 1.
  let some committed ← g.checkout pagePath.toString
    | return (page, [s!"{pagePath} is missing; generate it with `lake lean scripts/checks/compiler/trust_report.lean`"])
  if committed != page then
    let c := committed.splitOn "\n"
    let p := page.splitOn "\n"
    let first := ((List.range (max c.length p.length)).find? fun n => c[n]? != p[n]?).getD 0
    failures := failures.push (s!"{pagePath} differs from the generated page from line {first + 1}: committed " ++
      s!"{repr (c[first]?.getD "")}, generated {repr (p[first]?.getD "")}; regenerate with " ++
      "`lake lean scripts/checks/compiler/trust_report.lean` and review the diff")
  -- Check 2.
  let text := flat committed
  for p in r.premises do
    unless (text.splitOn (premiseEntry p)).length > 1 do
      failures := failures.push s!"catalog premise {p.id} is missing from {pagePath}"
  -- Check 3.
  let lines := ((committed.splitOn "\n").reverse.dropWhile (· == "")).reverse
  if lines.length > pageLines then
    failures := failures.push s!"{pagePath} has {lines.length} lines, more than one page ({pageLines})"
  for (l, n) in lines.zipIdx do
    if l.length > pageColumns then
      failures := failures.push s!"{pagePath}:{n + 1} has {l.length} characters, more than {pageColumns}"
  -- Checks 4 and 5.
  for m in snap.claims do
    failures := failures ++ (← theoremCheck m.claim).toArray
    if (← getEnv).contains m.claim.theoremName && m.text.isEmpty then
      failures := failures.push s!"{m.claim.theoremName} has no docstring to render"
  for p in r.premises do
    for d in locatedDeclarations p do
      unless (← getEnv).contains d do
        failures := failures.push s!"catalog premise {p.id} locates {d}, which is not in the environment"
  for d in [r.equality, r.acceptedEquality] do
    unless (match (← getEnv).find? d with | some (.defnInfo _) => true | _ => false) do
      failures := failures.push s!"{d} is not a definition"
  -- Check 6.
  let required := ((← read "required-checks.txt").splitOn "\n").filter fun l => !l.isEmpty && !l.startsWith "#"
  let jobs := r.checkers.map (·.job) ++ r.tests.flatMap fun t => match t.runs with
    | .landing js => js
    | _ => []
  for j in jobs do
    unless required.contains j do failures := failures.push s!"CI job {repr j} is not in required-checks.txt"
  let paths := r.tests.filterMap (fun t => match t.runs with
    | .onDemand path => some path
    | _ => none) ++ r.reviewerPacket.map (·.1)
  for p in paths do
    if (← g.checkout p).isNone then failures := failures.push s!"path {p} does not exist"
  let anchors := r.checkers.flatMap (·.anchors) ++ r.trusted.flatMap (·.anchors) ++ r.tests.flatMap (·.anchors)
  for a in anchors do
    match ← g.checkout a.path with
    | none => failures := failures.push s!"anchor file {a.path} does not exist"
    | some body =>
      unless (body.splitOn a.text).length > 1 do
        failures := failures.push s!"anchor text {repr a.text} does not occur in {a.path}"
  return (page, failures.toList)

/-! ## Controls -/

/-- A declaration lookup that answers `n` with `change` applied to the environment's answer. -/
def override (n : Name) (change : Decl → Decl) : Name → MetaM (Option Decl) := fun m => do
  let d ← envDecl m
  return if m == n then d.map change else d

/-- A checkout in which `path` reads as `text`. -/
def withFile (base : Checkout) (path : String) (text : Option String) : Checkout := fun p =>
  if p == path then pure text else base p

/-- A checkout whose committed page is what `g` generates: a control that changes the report or
the renderer isolates its check from staleness by committing the regenerated page. -/
def regenerated (g : Gate) : TermElabM Gate := do
  let (page, _) ← gate g
  return { g with checkout := withFile g.checkout pagePath.toString (some page) }

/-- A failure list's shape: exactly one failure, starting with `prefix`. -/
def onlyFailure (pre : String) (failures : List String) : Bool :=
  match failures with
  | [f] => f.startsWith pre
  | _ => false

/-- `page` with lines added until it has one more than `pageLines`. -/
def padded (page : String) : String :=
  let l := page.splitOn "\n"
  "\n".intercalate (l.dropLast ++ List.replicate (pageLines + 1 - (l.length - 1)) "x" ++ [""])

/-- `page` with its first line replaced by one character more than `pageColumns`. -/
def widened (page : String) : String :=
  "\n".intercalate ((page.splitOn "\n").set 0 (String.ofList (List.replicate (pageColumns + 1) 'x')))

/-- A replay script whose leanchecker invocation no longer names `ConcreteSpecEvidence`. -/
def changedReplay : Option String := some "leancheck \"$SPATH\" --verbose ConcreteSpec Concrete"

/-- Each control: a name, the gate run it makes, and the failures it must produce. Every control
runs the whole gate (`gate`), so dropping a check from it makes its control fail. -/
def controls : TermElabM (List (String × Bool)) := do
  let real := Gate.real
  let (page, _) ← gate real
  let stalePrefix := s!"{pagePath} differs from the generated page"
  let run (g : Gate) (pre : String) : TermElabM Bool := return onlyFailure pre (← gate g).2
  let mut out : List (String × Bool) := []
  -- Check 1: a reworded committed line; a changed statement, reached definition, docstring,
  -- catalog statement or located declaration leaves the committed page stale.
  let lines := page.splitOn "\n"
  out := out ++ [("staleness rejects a reworded committed line", ← run
    { real with checkout := withFile real.checkout pagePath.toString (some ("\n".intercalate (lines.set 0 "Reworded"))) }
    stalePrefix)]
  out := out ++ [("the gate rejects a missing committed page", ← run
    { real with checkout := withFile real.checkout pagePath.toString none } s!"{pagePath} is missing")]
  let weaken (d : Decl) : Decl := { d with meaning := d.meaning.map fun v => mkAnd (mkConst ``True) v }
  let trivialType (d : Decl) : Decl := { d with type := mkConst ``True }
  let reworded (d : Decl) : Decl := { d with doc := some "Reworded." }
  let undocumented (d : Decl) : Decl := { d with doc := none }
  out := out ++ [("staleness rejects a changed registered statement (`Slice0SourceToLCB`)", ← run
    { real with lookup := override ``Concrete.Premises.Slice0SourceToLCB weaken } stalePrefix)]
  out := out ++ [("staleness rejects a changed definition a statement reaches (`SourceLCBRefines`)", ← run
    { real with lookup := override ``Concrete.Slice0EndToEnd.SourceLCBRefines weaken } stalePrefix)]
  out := out ++ [("staleness rejects a weakened unregistered claim (`unsupported_refusal_primary`)", ← run
    { real with lookup := override `Concrete.Driver.Refusals.unsupported_refusal_primary trivialType }
    stalePrefix)]
  out := out ++ [("staleness rejects a changed docstring (`refusal_complete`)", ← run
    { real with lookup := override `Concrete.Driver.Refusals.refusal_complete reworded } stalePrefix)]
  out := out ++ [("staleness rejects a changed catalog statement (`P_stderr_exit`)", ← run
    { real with report := { real.report with premises := real.report.premises.map fun p =>
        if p.id == "P_stderr_exit" then { p with statement := p.statement ++ " reworded" } else p } } stalePrefix)]
  out := out ++ [("staleness rejects a changed declaration a premise locates (`P_output_directory_exclusive`)", ← run
    { real with lookup := override ``Concrete.Premises.P_output_directory_exclusive weaken } stalePrefix)]
  -- Check 2: a renderer that omits one premise, its page committed.
  for p in real.report.premises do
    let dropping := { real with render := fun r s => render r { s with premises := s.premises.filter (·.1.id != p.id) } }
    out := out ++ [(s!"coverage rejects a page without {p.id}", ← run (← regenerated dropping)
      s!"catalog premise {p.id} is missing")]
  -- Check 3: a renderer adding one line too many, or one overlong line, its page committed.
  let fits := (← gate real).2.isEmpty
  let longer := { real with render := fun r s => padded (render r s) }
  out := out ++ [("budget rejects one line too many", fits && (← run (← regenerated longer) s!"{pagePath} has"))]
  let wider := { real with render := fun r s => widened (render r s) }
  out := out ++ [("budget rejects one overlong line", fits && (← run (← regenerated wider) s!"{pagePath}:1 has"))]
  -- Check 4: a claim without a docstring; a premise locating an unknown declaration.
  out := out ++ [("the docstring check rejects an undocumented claim", ← run (← regenerated
    { real with lookup := override `Concrete.Driver.Refusals.forbids_unique undocumented })
    "Concrete.Driver.Refusals.forbids_unique has no docstring")]
  let unknownDecl := `ConcreteChecks.TrustReport.noSuchDeclaration
  out := out ++ [("the location check rejects an unknown declaration", ← run (← regenerated
    { real with report := { real.report with premises := real.report.premises.map fun p =>
        if p.id == "P_isa" then { p with locations := p.locations ++ [.declaration unknownDecl] } else p } })
    s!"catalog premise P_isa locates {unknownDecl}")]
  -- Check 5: an unknown theorem; a registered theorem paired with another registered statement;
  -- an equality name that is not a definition.
  out := out ++ [("the theorem check rejects an unknown name", ← run (← regenerated
    { real with report := { real.report with claims := real.report.claims.map fun c =>
        if c.theoremName == `Concrete.Driver.Refusals.not_forbids_of_ok then ⟨unknownDecl, none⟩ else c } })
    s!"{unknownDecl} is not in the environment")]
  out := out ++ [("the theorem check rejects another registered statement", ← run (← regenerated
    { real with report := { real.report with claims := real.report.claims.map fun c =>
        if c.theoremName == ``Concrete.Slice0EndToEnd.registered_refines then
          { c with statement := some ``Concrete.Premises.Slice0DriverRefines } else c } })
    "Concrete.Slice0EndToEnd.registered_refines does not prove")]
  out := out ++ [("the definition check rejects a theorem as the equality", ← run (← regenerated
    { real with report := { real.report with equality := `Concrete.Driver.Refusals.forbids_unique } })
    "Concrete.Driver.Refusals.forbids_unique is not a definition")]
  -- Check 6: an unknown job, a missing path, an anchor text that does not occur.
  out := out ++ [("the reference check rejects an unknown job", ← run (← regenerated
    { real with report := { real.report with tests := real.report.tests.map fun t =>
        if t.row == "rows" then { t with runs := .landing ["No such job"] } else t } })
    "CI job \"No such job\"")]
  out := out ++ [("the reference check rejects a missing path", ← run (← regenerated
    { real with report := { real.report with reviewerPacket := real.report.reviewerPacket.set 0 ("no/such/path", "x") } })
    "path no/such/path does not exist")]
  out := out ++ [("the anchor check rejects a changed invocation", ← run (← regenerated
    { real with checkout := withFile real.checkout "scripts/proofs/kernel_replay.sh" changedReplay })
    "anchor text")]
  return out

/-! ## Entry points -/

/-- Check the committed page and run the controls; never writes. -/
def main : CommandElabM Unit := do
  let (page, failures) ← liftTermElabM (gate Gate.real)
  let mut failures := failures.toArray
  for (what, ok) in ← liftTermElabM controls do
    if ok then IO.println s!"ok   control: {what}"
    else failures := failures.push s!"control failed: {what}"
  if failures.isEmpty then
    IO.println s!"ok   {pagePath} equals the generated trust report ({(page.splitOn "\n").length - 1} lines)"
  else
    throwError "trust report:\n{"\n".intercalate failures.toList}"

/-- Write the generated page, then check it as `main` does. Writes nothing when the generated page
would fail a check other than staleness (the gate run on it as committed). -/
def regenerate : CommandElabM Unit := do
  let (page, failures) ← liftTermElabM do gate (← regenerated Gate.real)
  unless failures.isEmpty do
    throwError "trust report: not written; the generated page fails:\n{"\n".intercalate failures}"
  IO.FS.writeFile pagePath page
  IO.println s!"trust report: wrote {pagePath}; review the diff"
  main

end ConcreteChecks.TrustReport
