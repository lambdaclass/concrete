import Concrete.Premises

/-!
# The slice-0 trust report (ROADMAP R-0763, part 1)

The one-page report `docs/slice0/TRUST_REPORT.md` is generated, never written by hand:
`scripts/checks/compiler/trust_report.lean` renders it with `render` and fails when the committed
page differs, when a catalog premise is missing from the committed page, or when the page exceeds
its one-page budget (`pageLines`, `pageColumns`).

What the page reads, and from where:

* The theorems it calls proved start with the registry's (`registered`): every registered chain's
  root and driver theorem with its statement (`Concrete.Driver.chains`, the table the
  theorem-chain gate and `concrete facts` read), the composed theorem's image step
  (`Concrete.Premises.composed`) and every discharged premise (`Concrete.Premises.discharges`).
  The gate refuses a plain sentence (`registryClaims`) for a theorem the registry does not name
  and a registry theorem without one. `extraClaims` adds the refusal theorems of R-0759 and the
  proved parts of R-0758, which no registry lists. The gate collects every theorem's axioms from
  its proof term.
* The premises it calls assumed are exactly `Concrete.Premises.all`, with their trust class and
  the row or rule that retires them, verbatim, grouped by the latter; `premiseGlosses` gives each
  one a plain-language gloss, bijectively (the gate refuses a missing or an extra gloss). The
  exact statement stays in `Concrete/PremiseCatalog.lean`.
* What is trusted outside the catalog (`trustedOutside`), what is tested only (`tests`), what no
  theorem or test covers (`notCovered`), the open audit findings (`openIssues`) and the reviewer
  packet (`reviewerPacket`) are data here. Every CI job such an entry names must be a line of
  `required-checks.txt`, every path must exist and every Lean name must resolve, or the gate fails.

Every sentence is meant to claim exactly what the cited Lean statement says. A change to a
statement must change its sentence here; the gate checks names, not meaning, so review reads both.
-/

namespace Concrete.TrustReport

open Lean

/-- One page: at most this many lines of at most `pageColumns` characters (one A4 page of
7-point monospace text, portrait). -/
def pageLines : Nat := 100
def pageColumns : Nat := 120

/-- The page's committed path. -/
def pagePath : String := "docs/slice0/TRUST_REPORT.md"

/-! ## What is proved -/

/-- A proved claim: the theorem, the Lean statement it proves when one is registered, and the
plain sentence. -/
structure Claim where
  theoremName : Name
  statement : Option Name
  plain : String

/-- The theorems the registry names, with their registered statements, in page order: chain roots
and driver theorems (`Driver.chains`), the composed theorem's image step, the discharges. -/
def registered : List (Name × Name) :=
  (Driver.chains.flatMap (fun c => [(c.root, c.rootStatement), (c.driver.1, c.driver.2)]) ++
    Premises.composed.map (fun c => (c.imageTheorem, c.imageStatement)) ++
    Premises.discharges.map (fun d => (d.theoremName, d.proposition))).eraseDups

/-- The plain sentence of every theorem in `registered`, keyed by the theorem. -/
def registryClaims : List (Name × String) := [
  (`Concrete.Slice0EndToEnd.registered_refines,
    "The end theorem (LCB). Every successful run of either route (checked, unchecked) of the " ++
    "registered slice-0 pipeline at an LCB profile, from a loaded `Source` to an `LCBInput`: the " ++
    "lexer's tokens satisfy the specification's `Lexes`, the parse satisfies `ParsesWith` for slice 0's " ++
    "parser and decodes to a program, the program is safe, and the output refines it (each finished " ++
    "output run has a finished source run with the same result and trace, each diverging one a diverging " ++
    "source run with the same trace, and the output is safe). LCB observes returns and traps only."),
  (`Concrete.Driver.run_refines,
    "Same, for the run `concrete build` executes."),
  (`Concrete.Slice0EndToEnd.registered_realizes_llvm,
    "LLVM. Assuming `P_print` at the bundle (`P_registered_print`), every successful run of either route " ++
    "at an LLVM profile is realized slot by slot (each stage's run and contract) up to the exact LLVM " ++
    "output. No source-to-LLVM refinement (ISS-0156)."),
  (`Concrete.Driver.run_realizes_llvm,
    "Same, for `concrete build`'s run."),
  (`Concrete.Slice0EndToEnd.registered_lcb_image,
    "LCB output to image: if a build's handoff consumes the registered output exactly and the LCB-path " ++
    "premises hold, the image's process prefixes are safe and its maximal runs refine the output's, under " ++
    "the launch and run conditions. No production native reference is registered (ISS-0159)."),
  (`Concrete.registeredSlice0Parsed_refines,
    "Safety and refinement, parse tree to typing."),
  (`Concrete.Premises.registeredMemorySSA_refines,
    "Memory-to-SSA behavior contract.")
]

/-- Proved claims no registry lists: the refusal theorems (R-0759) and the proved parts of the
independent-semantics comparison (R-0758). -/
def extraClaims : List Claim := [
  ⟨`Concrete.Driver.Refusals.refusal_sound, none,
    "Every refusal of the production run (both routes, every profile) is outside the slice-0 domain, " ++
    "forbidden by the specification under exactly the reported rule, the scanner's digit limit, or a " ++
    "backend refusal of a front-end-accepted program with no source cause."⟩,
  ⟨`Concrete.Driver.Refusals.refusal_complete, none,
    "Every source the specification forbids under a rule is refused under exactly that rule, unless the " ++
    "scanner's digit limit stops the run first."⟩,
  ⟨`Concrete.Driver.Refusals.forbids_unique, none,
    "On one route at most one rule forbids a source."⟩,
  ⟨`Concrete.Driver.Refusals.unsupported_refusal_primary, none,
    "For `AdmittedProduction@3` and `DecimalLiteral@1`, the reported primary span is the first " ++
    "out-of-slice event's."⟩,
  ⟨`ConcreteChecks.IndependentSpec.Agreement.decode_agrees, none,
    "Independent decoder and `checkSource` accept the same bytes."⟩,
  ⟨`ConcreteChecks.IndependentSpec.Agreement.run_agree, none,
    "Evaluators agree where the independent front end accepts."⟩,
  ⟨`ConcreteChecks.IndependentSpec.Agreement.fragment_agrees, none,
    "Same outcome, rule, offset on all of `fragment`."⟩
]

/-- The definition the R-0758 equality would be, and the tested weaker statement. -/
def equality : Name := `ConcreteChecks.IndependentSpec.Compare.Equivalent
def acceptedEquality : Name := `ConcreteChecks.IndependentSpec.Compare.AcceptedEquivalent

/-! ## What is assumed -/

/-- A plain-language gloss of every catalog premise, keyed by its id; the exact statement is the
catalog's. -/
def premiseGlosses : List (String × String) := [
  ("P_print", "LLVM's opaque behaviors for the printed modules match the safe BIR program's"),
  ("P_llvm_module_wf", "the LLVM modules a build writes are well formed"),
  ("P_llvm_module_semantics", "LLVM's native model runs them only as `P_print` interprets them"),
  ("P_toolchain[llvm]", "compiling well-formed modules to objects preserves behavior"),
  ("P_lcb_native", "LCB's native lowering (MIR to assembly) preserves behavior"),
  ("P_lcb_compatibility", "LCB's Linux path preserves behavior"),
  ("P_lcb_runtime_lowering", "LCB runtime lowering preserves behavior"),
  ("P_assembler", "assembling LCB body and runtime preserves behavior"),
  ("P_link_inputs", "driver-resolved link inputs preserve behavior"),
  ("P_linker", "linking preserves behavior"),
  ("P_image_decode", "the image decodes and the process follows the decoded execution"),
  ("P_loader", "loading the image for an admitted launch with enough stack preserves behavior"),
  ("P_rt", "runtime entry preserves behavior"),
  ("P_trap_site", "the runtime renders the specified trap on stderr"),
  ("P_image_stack", "each admitted launch has enough stack at the target profile's bound"),
  ("P_launch", "the OS admits the launch of the exact image"),
  ("P_live", "the OS schedules the run; a safe, non-diverging run reaches an observation"),
  ("P_stderr_exit", "stated in the catalog and at `Arm64Run.StderrReady`"),
  ("P_isa", "the machine model agrees with the real processor"),
  ("P_build_orchestration", "the build runner records the actual tool runs and bytes"),
  ("P_digest_binding", "replayed SHA-256 digests do not collide"),
  ("P_lean_kernel", "the Lean kernel checks the theorems correctly"),
  ("P_lean_compiler", "the Lean compiler and its C toolchain build `concrete` faithfully"),
  ("P_lean_runtime", "the Lean runtime runs `concrete` faithfully"),
  ("P_output_directory_exclusive", "no other process edits the output while publishing"),
  ("P_replay_identity", "replay digests identify its library")
]

/-- Premises whose page line must be exactly a pointer sentence of
`scripts/checks/lib/doc_links.py` (`POINTERS`, the R-0754 rule that prose points to these
declarations' Lean documentation instead of restating them): each is rendered on a line of its own,
and its gloss is a pointer, not a restatement. -/
def pointerPremises : List String := ["P_stderr_exit"]

/-! ## Trusted outside the catalog, tested only, not covered -/

/-- Something trusted that the premise catalog does not name, with the CI jobs that bear on it. -/
structure Trusted where
  what : String
  plain : String
  owner : String
  jobs : List String

def trustedOutside : List Trusted := [
  ⟨"Proof checkers", "leanchecker, con-leche and nanoda re-check the theorems; lean4lean and comparator " ++
    "do not run yet", "R-0762",
    ["Kernel replay (leanchecker)", "External re-check (spec and evidence)", "External re-check (compiler)"]⟩,
  ⟨"Toolchains and Nix seed", "pinned toolchains may come from the Nix binary cache; the pinned " ++
    "nixpkgs' bootstrap tools seed every Nix build; nothing rebuilds them from source yet",
    "R-0761", []⟩,
  ⟨"OS model fidelity", "that `platform.process` matches real OS execution is not a catalog premise",
    "R-0505", []⟩
]

/-- What the gate measures from the environment and the checkout. -/
structure Inputs where
  /-- Each proved claim's theorem with its axioms, sorted. -/
  axioms : List (Name × List Name)
  leanToolchain : String
  nixpkgsRev : String
  /-- `ConcreteChecks.IndependentSpec.Compare.buildCorpus.length`. -/
  corpusFiles : Nat

/-- Where a test runs. -/
inductive Runs where
  /-- In the named job of every landing (a line of `required-checks.txt`). -/
  | landing (job : String)
  /-- On demand only, through the named workflow or entry file. -/
  | onDemand (path : String)
  /-- Not on main yet. -/
  | notBuilt

/-- Test evidence: never counted as proof. -/
structure Test where
  row : String
  plain : Inputs → String
  runs : Runs

def tests : List Test := [
  ⟨"rows", fun _ => "each `tests/manifest.tsv` program, built by both backends, runs as its row expects",
    .landing "Tests (x86-64, rows)"⟩,
  ⟨"R-0756", fun _ => "every enumerated slice-0 program up to a leaf bound, both backends and routes, " ++
    "against the specification", .onDemand ".github/workflows/slice0-exhaustive.yml"⟩,
  ⟨"R-0757", fun _ => "compiler mutants, each to be stopped by a theorem, seal, fixture or row",
    .onDemand "scripts/checks/compiler/wrong_compiler.lean"⟩,
  ⟨"R-0758", fun i => s!"`{equality}` (same outcome, rule and offset on every file) is not proved; " ++
    "the corpus check finds disagreements, each explained by findings F1-F6. The fallback " ++
    s!"`{acceptedEquality}` (same accepted files, exits, trap sites) is tested, both routes, on " ++
    s!"the {i.corpusFiles} entries of `buildCorpus`", .landing "Lean build"⟩,
  ⟨"R-0760", fun _ => "byte-level fuzzing of the native front end", .notBuilt⟩,
  ⟨"R-0746", fun _ => "the ISA model against hardware", .notBuilt⟩,
  ⟨"R-0761", fun _ => "toolchains rebuilt from source, byte-identical on two hosts", .notBuilt⟩
]

/-- What no theorem and no test above covers, with the issue or row that owns it. -/
def notCovered : List (String × String) := [
  ("the files `concrete build` writes and their native images: no registered image claim binds them",
    "ISS-0159, R-0754"),
  ("LLVM from source to the module pair: no composed theorem", "ISS-0156"),
  ("the bytes the CLI reads: theorems start from a loaded `Source`; `Concrete.toml` refusals come first",
    "R-0760"),
  ("running out of stack: LCB has no exhaustion observation; `[policy] max-stack-bytes` is not enforced",
    "R-0754"),
  ("the primary span of every other refusal rule", "R-0759"),
  ("offline replay of a build in the kernel (`concrete verify`); builds record no receipt",
    "ISS-0160, R-0743 7d.4")
]

/-! ## Known open issues -/

/-- An audit finding's standing. `reported` is unconfirmed: the coordinator confirms or refutes it. -/
inductive Standing where
  | reported | confirmed | refuted

def Standing.name : Standing → String
  | .reported => "reported"
  | .confirmed => "confirmed"
  | .refuted => "refuted"

/-- A finding of an audit, recorded without a fix. -/
structure Finding where
  id : String
  standing : Standing
  plain : String

/-- The audit whose findings `openIssues` records. -/
def audit : String := "2026-12-11 red-team audit (agy)"

def openIssues : List Finding := [
  ⟨"B1", .reported, "trap codes wrap at 2^32 sites on LLVM, so `P_print` and `P_llvm_module_wf` fail there"⟩,
  ⟨"B2", .reported, "no theorem binds the published `lcb.exe` or `llvm.exe` to the specification"⟩,
  ⟨"B3", .reported, "no receipt is published; replay checks accept tampered tool pins, slot limits, binaries"⟩,
  ⟨"B4", .reported, "`native_trace_check.lean` accepts replaced executables and another program's build"⟩,
  ⟨"B5", .reported, "`[policy] max-stack-bytes` in `Concrete.toml` is accepted and ignored"⟩,
  ⟨"B6", .reported, "deep parenthesis nesting (or a 5 MiB comment, raised budget) makes `concrete build` abort"⟩,
  ⟨"B7", .reported, "`CONCRETE_PUBLICATION_CONTROL=wait` lets the stage be replaced after verification"⟩,
  ⟨"B8", .reported, "the development CLI honors `LD_PRELOAD` and an unpinned `CONCRETE_NATIVE_POLICY`"⟩
]

/-! ## Reviewer packet -/

/-- What an outside reviewer reads first, in order: a path and why. -/
def reviewerPacket : List (String × String) := [
  ("Concrete/Premises/Statements.lean", "statements"),
  ("Concrete/Chain/Compose.lean", "`SourceLCBRefines`"),
  ("Concrete/Interfaces/Behavior.lean", "`BehaviorRefinement`"),
  ("Concrete/PremiseCatalog.lean", "premises"),
  ("Concrete/Driver/Refusals.lean", "refusals"),
  ("Concrete/Driver/Slice0Registration.lean", "chains")
]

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

/-- Every theorem the page calls proved, in page order. -/
def claims : List Claim :=
  registered.map (fun (t, s) => ⟨t, some s, (registryClaims.lookup t).getD ""⟩) ++ extraClaims

/-- How a premise is named on the page; the gate's coverage check looks for exactly this. -/
def premiseEntry (p : Premises.Premise) : String := s!"`{p.id}` ({p.trust.name})"

private def code (n : Name) : String := s!"`{n}`"

private def axiomsText (axs : List Name) : String :=
  if axs.isEmpty then "none" else ", ".intercalate (axs.map toString)

private def runsText : Runs → String
  | .landing job => s!"every landing, CI job \"{job}\""
  | .onDemand path => s!"on demand (`{path}`); no run result is recorded here"
  | .notBuilt => "not on main yet"

/-- The page. -/
def render (i : Inputs) : String :=
  let common := match i.axioms with
    | [] => none
    | (_, a) :: rest => if rest.all (·.2 == a) then some a else none
  let proved := claims.flatMap fun c =>
    let head := match c.statement with
      | some s => s!"{code c.theoremName} : {code s}."
      | none => s!"{code c.theoremName}."
    let axs := match common with
      | some _ => ""
      | none => s!" Axioms: {axiomsText ((i.axioms.lookup c.theoremName).getD [])}."
    wrap "- " "  " s!"{head} {c.plain}{axs}"
  let entry (p : Premises.Premise) := s!"{premiseEntry p} {(premiseGlosses.lookup p.id).getD ""}"
  let grouped := Premises.all.filter (!pointerPremises.contains ·.id)
  let assumed := (grouped.map (·.retiredBy)).eraseDups.flatMap (fun owner =>
      wrap s!"- {owner}: " "  " ("; ".intercalate ((grouped.filter (·.retiredBy == owner)).map entry) ++ ".")) ++
    (Premises.all.filter (pointerPremises.contains ·.id)).map fun p => s!"- {p.retiredBy}: {entry p}."
  let trusted := trustedOutside.flatMap fun t =>
    let jobs := if t.jobs.isEmpty then "" else
      s!" CI: {", ".intercalate (t.jobs.map fun j => s!"\"{j}\"")}."
    wrap s!"- {t.what}: " "  " s!"{t.plain} ({t.owner}).{jobs}"
  let lines :=
    ["# Slice 0 trust report",
     "Generated by `scripts/checks/compiler/trust_report.lean` from the Lean registry `concrete facts` prints.",
     s!"Do not edit. Lean `{i.leanToolchain}`, nixpkgs `{i.nixpkgsRev}`."] ++
    ["## Proved (checked by the Lean kernel)"] ++
    (match common with
      | some a => wrap "" "" s!"Every theorem below depends on exactly these axioms: {axiomsText a}."
      | none => []) ++
    proved ++
    ["## Assumed: catalog premises by what retires them (trust class); exact text in `Concrete/PremiseCatalog.lean`"] ++
    assumed ++
    ["## Trusted outside the catalog"] ++ trusted ++
    ["## Tested only (tests, never proofs)"] ++
    tests.flatMap (fun t => wrap s!"- {t.row}: " "  " s!"{t.plain i}; {runsText t.runs}.") ++
    ["## Not covered"] ++
    notCovered.flatMap (fun (what, owner) => wrap "- " "  " s!"{what} ({owner}).") ++
    [s!"## Known open issues: the {audit}, recorded, not fixed"] ++
    openIssues.flatMap (fun f => wrap s!"- {f.id} ({f.standing.name}): " "  " f.plain) ++
    ["## For an outside reviewer: read first"] ++
    wrap "" "" ("This page, then " ++ "; ".intercalate
      (reviewerPacket.zipIdx.map fun ((path, why), n) => s!"({n + 1}) `{path}`: {why}") ++ ".")
  "\n".intercalate lines ++ "\n"

end Concrete.TrustReport
