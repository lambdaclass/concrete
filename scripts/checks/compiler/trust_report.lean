import Lean.Elab.Command
import Lean.Util.CollectAxioms
import Concrete
import Concrete.TrustReport
import ConcreteChecks.IndependentSpec.Agreement
import ConcreteChecks.IndependentSpec.Compare

/-!
# The trust-report gate (ROADMAP R-0763)

Generates the slice-0 trust report (`Concrete.TrustReport.render`) and compares it with the
committed page `docs/slice0/TRUST_REPORT.md`. Run from the repository root inside `nix develop`:

    lake lean scripts/checks/compiler/trust_report.lean                          # check
    CONCRETE_TRUST_REPORT=update lake lean scripts/checks/compiler/trust_report.lean  # regenerate

`scripts/checks/compiler/slice0_trusted_base.sh` (gate 9) runs the check. It fails, naming each
cause, when:

1. the committed page differs from the generated one (staleness);
2. a catalog premise (`Concrete.Premises.all`) has no entry (`premiseEntry`: its id and trust
   class) on the committed page;
3. the committed page exceeds one page (`pageLines` lines of at most `pageColumns` characters);
4. the plain sentences are not a bijection with what they describe: `registryClaims` with the
   theorems the registry names (chain roots and driver theorems, the composed image step, the
   discharges), `premiseGlosses` with the catalog's ids; or a `pointerPremises` id is not a
   catalog id;
5. a claimed theorem is not a theorem of the environment, or a registered one does not conclude
   its registered statement; `equality` or `acceptedEquality` is not a definition;
6. a CI job an entry names is not a line of `required-checks.txt`, or a path an entry names does
   not exist.

Every theorem's axioms are collected from its proof term and printed on the page, so a new axiom
(`sorryAx` included) changes the page and fails the comparison.

Controls (each must make exactly its check report a failure; any control that passes fails the
gate): the page with one premise's entry removed, for every premise (check 2); the page with one
extra line and with one overlong line (check 3); a gloss list missing one id and with one unknown id,
and a claim list with one theorem dropped (check 4); a nonexistent theorem name and a registered
theorem paired with another registered statement (check 5); an
unknown job and a missing path (check 6); the page with one line reworded (check 1).
-/

open Lean Elab Command Meta Concrete Concrete.TrustReport

namespace TrustReportGate

/-- Failures of a bijection between `expected` and `given` keys. -/
def bijection (what : String) (expected actual : List String) : List String :=
  (expected.filter (fun k => !actual.contains k)).map (fun k => s!"{what}: missing {k}") ++
  (actual.filter (fun k => !expected.contains k)).map (fun k => s!"{what}: not in the source of truth: {k}") ++
  (actual.eraseDups.filter (fun k => (actual.filter (· == k)).length > 1)).map
    (fun k => s!"{what}: repeated {k}")

/-- Check 4. -/
def bijections (claimKeys : List Name) (glossKeys : List String) : List String :=
  bijection "registry claim" (registered.map (·.1.toString)) (claimKeys.map toString) ++
  bijection "premise gloss" (Premises.all.map (·.id)) glossKeys ++
  (pointerPremises.filter (fun id => !(Premises.all.map (·.id)).contains id)).map
    (fun id => s!"pointer premise {id} is not a catalog premise")

/-- The page's words joined by single spaces, so an entry wrapped across lines is found. -/
def flat (page : String) : String :=
  " ".intercalate ((page.split Char.isWhitespace).toList.map (·.toString) |>.filter (· ≠ ""))

/-- Check 2: every catalog premise has its entry (`premiseEntry`: id and trust class). -/
def coverage (page : String) : List String :=
  let text := flat page
  Premises.all.filterMap fun p =>
    if (text.splitOn (premiseEntry p)).length > 1 then none
    else some s!"catalog premise {p.id} is missing from {pagePath}"

/-- Check 3. -/
def budget (page : String) : List String :=
  let lines := ((page.splitOn "\n").reverse.dropWhile (· == "")).reverse
  (if lines.length > pageLines then
    [s!"{pagePath} has {lines.length} lines, more than one page ({pageLines})"] else []) ++
  (lines.zipIdx.filterMap fun (l, n) =>
    if l.length > pageColumns then
      some s!"{pagePath}:{n + 1} has {l.length} characters, more than {pageColumns}" else none)

/-- Check 1. -/
def stale (committed generated : String) : List String :=
  if committed == generated then [] else
  let c := committed.splitOn "\n"
  let g := generated.splitOn "\n"
  let first := ((List.range (max c.length g.length)).find? fun n => c[n]? != g[n]?).getD 0
  [s!"{pagePath} differs from the generated page from line {first + 1}: committed " ++
    s!"{repr (c[first]?.getD "")}, generated {repr (g[first]?.getD "")}; regenerate with " ++
    "CONCRETE_TRUST_REPORT=update and review the diff"]

/-- Check 5 for one name: a theorem, proving `statement` when one is registered. A statement
with parameters (a discharged premise's proposition) is closed over them, so the theorem must
prove it at every argument. -/
def theoremCheck (n : Name) (statement : Option Name) : MetaM (List String) := do
  match (← getEnv).find? n with
  | some (.thmInfo info) =>
    match statement with
    | none => return []
    | some s =>
      let stmt ← mkConstWithLevelParams s
      let expected ← forallTelescope (← inferType stmt) fun xs _ => mkForallFVars xs (mkAppN stmt xs)
      return if ← isDefEq info.type expected then [] else [s!"{n} does not prove its registered statement {s}"]
  | some _ => return [s!"{n} is not a theorem"]
  | none => return [s!"{n} is not in the environment"]

/-- Check 6. -/
def references (required : List String) (jobs paths : List String) : IO (List String) := do
  let missingJobs := jobs.filter (fun j => !required.contains j)
  let missingPaths ← paths.filterM fun p => return !(← System.FilePath.pathExists ⟨p⟩)
  return missingJobs.map (fun j => s!"CI job {repr j} is not in required-checks.txt") ++
    missingPaths.map (fun p => s!"path {p} does not exist")

def namedJobs : List String :=
  trustedOutside.flatMap (·.jobs) ++ tests.filterMap fun t => match t.runs with
    | .landing job => some job
    | _ => none

def namedPaths : List String :=
  tests.filterMap (fun t => match t.runs with
    | .onDemand path => some path
    | _ => none) ++ reviewerPacket.map (·.1)

def nixpkgsRev : IO String := do
  let json ← IO.ofExcept (Json.parse (← IO.FS.readFile "flake.lock"))
  IO.ofExcept do
    let locked ← (← (← json.getObjVal? "nodes").getObjVal? "nixpkgs").getObjVal? "locked"
    locked.getObjValAs? String "rev"

end TrustReportGate

open TrustReportGate in
#eval show CommandElabM Unit from do
  let mut failures : Array String := #[]
  -- Check 5, and every claim's axioms.
  let mut axioms : List (Name × List Name) := []
  for c in claims do
    failures := failures ++ (← liftTermElabM (theoremCheck c.theoremName c.statement)).toArray
    if (← getEnv).contains c.theoremName then
      axioms := axioms ++ [(c.theoremName, ((← liftCoreM (collectAxioms c.theoremName)).qsort Name.lt).toList)]
  for d in [equality, acceptedEquality] do
    unless (match (← getEnv).find? d with | some (.defnInfo _) => true | _ => false) do
      failures := failures.push s!"{d} is not a definition"
  failures := failures ++ (bijections (registryClaims.map (·.1)) (premiseGlosses.map (·.1))).toArray
  let required := ((← IO.FS.readFile "required-checks.txt").splitOn "\n").filter
    fun l => !l.isEmpty && !l.startsWith "#"
  failures := failures ++ (← references required namedJobs namedPaths).toArray
  let page := render {
    axioms
    leanToolchain := (← IO.FS.readFile "lean-toolchain").trimAscii.toString
    nixpkgsRev := ← nixpkgsRev
    corpusFiles := ConcreteChecks.IndependentSpec.Compare.buildCorpus.length }
  failures := failures ++ (budget page).toArray
  if (← IO.getEnv "CONCRETE_TRUST_REPORT") == some "update" then
    IO.FS.writeFile pagePath page
    IO.println s!"trust report: wrote {pagePath}; review the diff"
  let committed ← try IO.FS.readFile pagePath catch _ => pure ""
  failures := failures ++ (stale committed page).toArray ++ (coverage committed).toArray ++
    (budget committed).toArray
  -- Controls: each mutation must make exactly its check fail.
  let lines := page.splitOn "\n"
  let mut controls : Array (String × Bool) := #[]
  for p in Premises.all do
    let without := (flat page).replace (premiseEntry p) "control"
    controls := controls.push (s!"coverage rejects the page without {p.id}",
      coverage without == [s!"catalog premise {p.id} is missing from {pagePath}"])
  -- The budget controls isolate their check only on a page within the budget.
  let fits := (budget page).isEmpty
  let extra := "\n".intercalate (lines.dropLast ++ List.replicate (pageLines + 1 - (lines.length - 1)) "x")
  controls := controls.push ("budget rejects one line too many", fits && (budget extra).length == 1)
  let wide := "\n".intercalate (lines.set 0 (String.ofList (List.replicate (pageColumns + 1) 'x')))
  controls := controls.push ("budget rejects one overlong line", fits && (budget wide).length == 1)
  let glosses := premiseGlosses.map (·.1)
  controls := controls.push ("the gloss bijection rejects a missing gloss",
    (bijections (registryClaims.map (·.1)) glosses.tail).length == 1)
  controls := controls.push ("the gloss bijection rejects an unknown gloss",
    (bijections (registryClaims.map (·.1)) (glosses ++ ["P" ++ "_unknown_control"])).length == 1)
  controls := controls.push ("the claim bijection rejects a dropped registry theorem",
    (bijections (registryClaims.map (·.1)).tail glosses).length == 1)
  controls := controls.push ("the theorem check rejects an unknown name",
    (← liftTermElabM (theoremCheck `TrustReportGate.noSuchTheorem none)).length == 1)
  controls := controls.push ("the theorem check rejects another registered statement",
    (← liftTermElabM (theoremCheck `Concrete.Slice0EndToEnd.registered_refines
      (some `Concrete.Premises.Slice0DriverRefines))).length == 1)
  controls := controls.push ("the reference check rejects an unknown job",
    (← references required ["No such job"] []).length == 1)
  controls := controls.push ("the reference check rejects a missing path",
    (← references required [] ["no/such/path"]).length == 1)
  let reworded := "\n".intercalate (lines.set 0 "# Reworded")
  controls := controls.push ("the comparison rejects a reworded line", (stale reworded page).length == 1)
  for (what, ok) in controls do
    if ok then IO.println s!"ok   control: {what}"
    else failures := failures.push s!"control failed: {what}"
  if failures.isEmpty then
    IO.println s!"ok   {pagePath} equals the generated trust report ({lines.length - 1} lines)"
  else
    throwError "trust report:\n{"\n".intercalate failures.toList}"
