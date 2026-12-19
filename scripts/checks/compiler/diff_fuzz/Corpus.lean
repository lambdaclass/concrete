import Slice0
import Concrete.Stages
import Concrete.Driver.Registry
import Concrete.Driver.SourceLimits
import Concrete.Memory.Evaluate
import Concrete.BIR.Evaluate
import ConcreteChecks.Exhaustive.Expect

/-! The generated corpus against the specification.

Every case of the campaign, and the repaired program of every mutated case, is judged on both
routes and both backends. The specification's side is `Exhaustive.specification`, the evaluator the
exhaustive harness and the fixture inventory are judged against, on the same source bytes. The
compiler's side is what the registered stages report in process: the source limits and the
registered pipeline (`Driver.sourceLimitRefusal`, `Driver.carriers`), the refusal rendered as
`concrete build` prints it (`Refusal.renderIn`, with its exit status), or else the evaluation of
the Memory and BIR carriers (`Memory.Evaluate.evaluate`, `BIR.Evaluate.evaluate`, each sound for its
registered execution). A refusal is judged as the exhaustive harness judges a build's stderr
(`Exhaustive.printsRefusal`): its stage, rule and place. The emitted bytes are not run here.

The generator's tree prediction is its own expectation: it must agree with the specification's
outcome class (subject `generator`), and it guides shrinking. It never decides the verdict. -/
namespace Slice0Fuzz.Gate

open Concrete
set_option autoImplicit false

/-- The project-relative path every case is loaded at, by the compiler and by the specification. -/
private def path : String := "src/main.con"

/-- The step bound of both carrier evaluators. -/
private def fuel : Nat := 100000

/-- What the registered compiler reports for a source on one route and backend: an evaluated
carrier's return or trap, or the exit status and the line `concrete build` prints when it stops. -/
private inductive Observed where
  | returned (status : Nat) (stderr : ByteArray)
  | trapped (status : Nat) (stderr : ByteArray)
  | stopped (exit : Nat) (line : String)

private def Observed.render : Observed → String
  | .returned s e => s!"returns, exit {s}, stderr {(Exhaustive.text e).quote}"
  | .trapped s e => s!"traps, exit {s}, stderr {(Exhaustive.text e).quote}"
  | .stopped n line => s!"stops, exit {n}, {line.quote}"

private def Observed.kind : Observed → String
  | .returned .. => "returns" | .trapped .. => "traps" | .stopped n _ => s!"stops {n}"

private def Observed.ofHosted {ε : Type} [Repr ε] (carrier : String) :
    Except ε ConcreteSpec.Transition.Observation → Except String Observed
  | .ok (.returned status stderr) => .ok (.returned status.toNat stderr)
  | .ok (.trapped status _ _ stderr) => .ok (.trapped status.toNat stderr)
  | .ok _ => .error s!"{carrier}: an observation slice 0 does not produce"
  | .error why => .error s!"{carrier}: no observation ({repr why})"

private def routeName : Interfaces.Route → String
  | .checked => "checked" | .unchecked => "unchecked"

private def backendName : Interfaces.BackendKind → String
  | .lcb => "lcb" | .llvm => "llvm"

/-- The compiler's observations of `input` on `route` and `backend`, by carrier (`refusal` when it
stops). An error is a carrier its evaluator gives no hosted observation. -/
private def observe (backend : Interfaces.BackendKind) (route : Interfaces.Route) (input : Stages.Input) :
    Except String (List (String × Observed)) := do
  let src := input.stageSource
  let stop (r : Concrete.Refusal) : List (String × Observed) :=
    [("refusal", .stopped r.exitCode.toNat ((r.renderIn { source := some src }).push '\n'))]
  if let some r := Driver.sourceLimitRefusal src then return stop r
  let profile := Driver.productionProfile backend .x86_64Linux Driver.productionSSAWork
    Driver.productionImageStackBytes
  match Driver.carriers (Driver.production profile) route src with
  | .error failure => return stop (failure.toRefusal backend)
  | .ok c =>
    return [("Memory", ← Observed.ofHosted "Memory" (Memory.Evaluate.evaluate c.memory fuel)),
      ("BIR", ← Observed.ofHosted "BIR" (BIR.Evaluate.evaluate c.bir fuel))]

/-- The specification's side of a source: its answer on each route, and where the scanner stops
(`Exhaustive.scannerCutoff`) with the rule that cites it. -/
private structure Spec where
  checked : Exhaustive.Expected
  unchecked : Exhaustive.Expected
  scanner : Option (Nat × ConcreteSpec.Core.RuleId × Exhaustive.Place)

private def Spec.on (s : Spec) : Interfaces.Route → Exhaustive.Expected
  | .checked => s.checked | .unchecked => s.unchecked

private def specify (bytes : ByteArray) : Except String Spec := do
  let answer (route : Exhaustive.Route) : Except String Exhaustive.Expected :=
    return (← Exhaustive.specification path bytes route).expected
  let some withinLimit := ConcreteSpec.Core.slice0Rules.find?
      (·.name == ``ConcreteSpec.Core.Slice0Rules.WithinLimit)
    | throw "WithinLimit is not registered"
  let scanner := (Exhaustive.scannerCutoff (← Exhaustive.sourceOf path bytes).2).map fun (limit, span) =>
    (limit, withinLimit, Exhaustive.placeOf (ConcreteSpec.StageInterface.surfaceFileSpan span))
  return ⟨← answer .checked, ← answer .unchecked, scanner⟩

/-- A resource limit of a backend, which the specification does not model: the generator's boundary
chains predict it. -/
private structure Limit where
  resource : String
  measured : Nat
  limit : Nat

/-- What the compiler must report on a route and backend. -/
private inductive Demand where
  /-- The specification's answer. -/
  | answer (expected : Exhaustive.Expected)
  /-- A resource limit stops the build before it has an answer: this exit status and line. -/
  | cutoff (exit : Nat) (line : String)

private def Demand.render : Demand → String
  | .answer e => e.render
  | .cutoff n line => s!"stops, exit {n}, {line.quote}"

private def Demand.kind : Demand → String
  | .answer (.exit _) => "exit" | .answer (.trap ..) => "trap" | .answer (.refuse ..) => "refuse"
  | .answer (.gap _) => "gap" | .cutoff .. => "cutoff"

/-- The scanner stops first; the backend's limit applies to a program the front end accepts. -/
private def demandOf (spec : Spec) (route : Interfaces.Route) (backend : Interfaces.BackendKind)
    (limit : Option Limit) : Demand :=
  match spec.scanner, limit with
  | some (n, rule, place), _ => .cutoff 2 (Exhaustive.scannerLimitLine n rule place path)
  | none, some l =>
    .cutoff 2 (Exhaustive.backendLimitLine (backendName backend).toUpper l.resource l.measured l.limit)
  | none, none => .answer (spec.on route)

/-- Whether the compiler's observation is what the demand says. A gap matches nothing. -/
private def Demand.judge : Demand → Observed → Bool
  | .answer (.exit n), .returned s e => s == n && e.isEmpty
  | .answer (.trap n bytes), .trapped s e => s == n && e.data == bytes.data
  | .answer (.refuse stage rule a b l c), .stopped 1 line =>
    Exhaustive.printsRefusal stage rule a b l c path line
  | .cutoff n line, .stopped m line' => n == m && line == line'
  | _, _ => false

/-- Whether the specification's outcome classes are the ones the generator predicted. -/
private def agreesWithGenerator (expected : Expected) (spec : Spec) : Bool :=
  let refuses : Exhaustive.Expected → Bool | .refuse .. => true | _ => false
  let traps : Exhaustive.Expected → Bool | .trap .. => true | _ => false
  match expected with
  | .exit v => spec.checked == .exit v.toNat && spec.unchecked == .exit v.toNat && spec.scanner.isNone
  | .overflow _ => refuses spec.checked && traps spec.unchecked && spec.scanner.isNone
  | .refusal _ => refuses spec.checked && refuses spec.unchecked && spec.scanner.isNone
  | .scannerExhaustion => refuses spec.checked && refuses spec.unchecked && spec.scanner.isSome

/-- One field on which the compiler and the specification differ: `subject` is
`ROUTE BACKEND CARRIER`, or `generator`. `key` is what a shrunk candidate must reproduce. -/
private structure Discrepancy where
  subject : String
  key : String
  detail : String

/-- A planted error: a change to one side's real result, before the comparison judges it. -/
private structure Plant where
  compiler : Interfaces.Route → Interfaces.BackendKind → String → Observed → Observed := fun _ _ _ o => o
  spec : Interfaces.Route → Exhaustive.Expected → Exhaustive.Expected := fun _ e => e
  demand : Interfaces.Route → Interfaces.BackendKind → Demand → Demand := fun _ _ d => d

private def routes : List Interfaces.Route := [.checked, .unchecked]
private def backends : List Interfaces.BackendKind := [.lcb, .llvm]

/-- What the gate knows of the compiler's resources on one case: the routes the compiler is run on,
and the backend limits predicted on each route and backend. -/
private structure Bounds where
  routes : List Interfaces.Route := routes
  limit : Interfaces.Route → Interfaces.BackendKind → Option Limit := fun _ _ => none

/-- The judged result of a case: its discrepancies, and the subjects where LCB stopped at an
unpredicted resource limit on a program the specification gives a return or a trap. Such a stop
is the compiler declining, which the correctness theorem allows; it is counted and reported, and
is not a disagreement. -/
private structure Judged where
  found : List Discrepancy := []
  declined : List String := []

/-- An unpredicted LCB limit, on a program whose specification answer is a return or a trap. In this
corpus they are the LCB value ceiling on the unchecked route. The LLVM backend is never allowed to
decline here. -/
private def declines (backend : Interfaces.BackendKind) : Demand → Observed → Bool
  | .answer (.exit _), .stopped 2 line | .answer (.trap ..), .stopped 2 line =>
    backend == .lcb && line.startsWith "BACKEND-LIMIT: incomplete (LCB backend: "
  | _, _ => false

/-- Compare the compiler with the specification on `input`. The specification is asked on both
routes whatever `bounds` say. An error is a case neither side can be judged on: a path the loader
refuses, a file the specification's reader cannot decide, a carrier its evaluator does not finish. -/
private def compareCase (input : Input) (bounds : Bounds) (plant : Plant := {}) :
    Except String Judged := do
  let bytes := input.source
  let loaded ← (Stages.Input.load path bytes).mapError (·.message)
  let spec ← specify bytes
  let mut judged : Judged := {}
  unless agreesWithGenerator input.expected spec do
    judged := { judged with found := [⟨"generator", "generator", s!"predicted {repr input.expected}; \
      specification: checked {spec.checked.render}, unchecked {spec.unchecked.render}, \
      scanner {spec.scanner.isSome}"⟩] }
  let planted : Spec := ⟨plant.spec .checked spec.checked, plant.spec .unchecked spec.unchecked,
    spec.scanner⟩
  for route in bounds.routes do
    for backend in backends do
      let demand := plant.demand route backend (demandOf planted route backend (bounds.limit route backend))
      for (carrier, o) in ← observe backend route loaded do
        let o := plant.compiler route backend carrier o
        let subject := s!"{routeName route} {backendName backend} {carrier}"
        if demand.judge o then continue
        if declines backend demand o then
          judged := { judged with declined := judged.declined ++ [subject] }
        else
          judged := { judged with found := judged.found ++ [⟨subject, s!"{subject}: {demand.kind} / {o.kind}",
            s!"specification {demand.render}; compiler {o.render}"⟩] }
  return judged

/-- The boundary chains (`witnesses` 10 to 13). On the checked route each nonoverflowing addition
lowers to four LCB definitions and values, so from 121 additions on an LCB limit stops the build. The
compiler runs them on the checked route only: on the unchecked route each stops at the SSA work
limit after about 37 s in this gate (ISS-0196), which the exhaustive harness's inventory checks
(`lcb_value_limit.con`). -/
private def boundsOf (seed : Seed) : Bounds :=
  if seed.campaign != 20261207 || seed.index < 10 || seed.index > 13 then {} else
  { routes := [.checked]
    limit := fun route backend => match route, backend, seed.index with
      | .checked, .lcb, 11 => some ⟨"definitions", 484, 480⟩
      | .checked, .lcb, 12 => some ⟨"definitions", 488, 480⟩
      | .checked, .lcb, 13 => some ⟨"values", 492, 488⟩
      | _, _, _ => none }

/-- The number of cases of the gate's campaign. -/
private def caseCount : Nat := 200

/-- The number of discrepancies shrunk before the gate reports them all. -/
private def shrinkBudget : Nat := 3

/-- The inputs judged for a key: the case, and the unmutated program of a mutated case. -/
private def inputsOf (input : Input) : List (String × Input) :=
  match input with
  | .mutated _ program layout => [("", input), (" repaired", .typed program layout)]
  | _ => [("", input)]

private def fail {α : Type} (message : String) : IO α := throw (IO.userError message)

/-- Write a line to the process's stderr now. `#eval` holds back what `IO.eprintln` writes until
the command ends, and a gate stopped by its time bound must still have printed its discrepancies. -/
private def say (line : String) : IO Unit := do
  let h ← IO.FS.Handle.mk "/dev/stderr" .append
  h.putStrLn line
  h.flush

/-- Shrink a discrepancy under the same comparison (a candidate other than the case itself has no
predicted limits), and print its replay record. -/
private def report (seed : Seed) (input : Input) (bounds : Bounds) (plant : Plant)
    (first : Discrepancy) (shrinkIt : Bool) : IO Unit := do
  let minimized ← if !shrinkIt then pure none else some <$> shrink input fun candidate => do
    let bounds' := if candidate.source.data == input.source.data then bounds else {}
    return (← IO.ofExcept (compareCase candidate bounds' plant)).found.any (·.key == first.key)
  say s!"  record {(caseRecord seed input minimized).compress}"

/-- The planted controls: each changes one side of one real case, and the comparison must report it
on exactly the planted subjects, and nothing else. -/
private def controls : IO Unit := do
  let seeded (index : Nat) : Seed := ⟨20261207, index⟩
  -- `…, bytes a..b]` → `…, bytes a..b+1]`: the stop of the line's citation.
  let shiftStop (line : String) : String :=
    match line.toList.reverse with
    | '\n' :: ']' :: rest =>
      let digits := rest.takeWhile Char.isDigit
      String.ofList (rest.drop digits.length).reverse ++
        toString ((String.ofList digits.reverse).toNat! + 1) ++ "]\n"
    | _ => line ++ "?"
  let nextRevision (rule : String) : String :=
    match rule.splitOn "@" with
    | [name, rev] => s!"{name}@{rev.toNat!.succ}"
    | _ => rule ++ "?"
  let reviseCited (line : String) : String :=
    match line.splitOn " [rule " with
    | [head, tail] =>
      match tail.splitOn ", " with
      | rule :: rest => head ++ " [rule " ++ String.intercalate ", " (nextRevision rule :: rest)
      | [] => line ++ "?"
    | _ => line ++ "?"
  let onlyAt (route : Interfaces.Route) (backend : Interfaces.BackendKind) (carrier : String)
      (change : Observed → Observed) : Plant :=
    { compiler := fun r b c o => if r == route && b == backend && c == carrier then change o else o }
  let atRoute (route : Interfaces.Route) (change : Exhaustive.Expected → Exhaustive.Expected) : Plant :=
    { spec := fun r e => if r == route then change e else e }
  let atDemand (route : Interfaces.Route) (backend : Interfaces.BackendKind) (change : Demand → Demand) : Plant :=
    { demand := fun r b d => if r == route && b == backend then change d else d }
  let overLimit ← IO.ofExcept (specify (generate (seeded 15)).source)
  let some (limit, rule, place) := overLimit.scanner | fail "the over-limit case has no scanner cutoff"
  -- (name, case, plant, the subjects it must be reported on)
  let cases : List (String × Nat × Plant × (String → Bool)) := [
    ("compiler: another return status", 45,
      onlyAt .checked .lcb "Memory" fun | .returned s e => .returned (s + 1) e | o => o,
      (· == "checked lcb Memory")),
    ("compiler: another trap line", 6,
      onlyAt .unchecked .llvm "BIR" fun | .trapped s e => .trapped s (e.extract 0 (e.size - 1)) | o => o,
      (· == "unchecked llvm BIR")),
    ("compiler: another trap status", 6,
      onlyAt .unchecked .lcb "Memory" fun | .trapped s e => .trapped (s + 1) e | o => o,
      (· == "unchecked lcb Memory")),
    ("compiler: another refusal span", 30,
      onlyAt .checked .llvm "refusal" fun | .stopped n line => .stopped n (shiftStop line) | o => o,
      (· == "checked llvm refusal")),
    ("compiler: another rule revision", 30,
      onlyAt .unchecked .lcb "refusal" fun | .stopped n line => .stopped n (reviseCited line) | o => o,
      (· == "unchecked lcb refusal")),
    ("compiler: a refusal at another exit status", 20,
      onlyAt .checked .lcb "refusal" fun | .stopped _ line => .stopped 2 line | o => o,
      (· == "checked lcb refusal")),
    ("compiler: an LLVM limit in place of a return", 45,
      onlyAt .unchecked .llvm "Memory" fun _ =>
        .stopped 2 (Exhaustive.backendLimitLine "LLVM" "values" 489 488),
      (· == "unchecked llvm Memory")),
    ("compiler: an LCB limit in place of a refusal", 30,
      onlyAt .unchecked .lcb "refusal" fun _ =>
        .stopped 2 (Exhaustive.backendLimitLine "LCB" "values" 489 488),
      (· == "unchecked lcb refusal")),
    ("specification: another return value", 45,
      atRoute .checked fun | .exit n => .exit (n + 1) | e => e,
      (·.startsWith "checked ")),
    ("specification: another trap line", 6,
      atRoute .unchecked fun | .trap n b => .trap n (b.extract 0 (b.size - 1)) | e => e,
      (·.startsWith "unchecked ")),
    ("specification: another refusal column", 30,
      atRoute .checked fun | .refuse s r a b l c => .refuse s r a b l (c + 1) | e => e,
      (·.startsWith "checked ")),
    ("specification: another rule revision", 30,
      atRoute .unchecked fun | .refuse s r a b l c => .refuse s (nextRevision r) a b l c | e => e,
      (·.startsWith "unchecked ")),
    ("specification: the lexical stage in place of encoding", 16,
      atRoute .checked fun | .refuse .encoding r a b l c => .refuse .lex r a b l c | e => e,
      (·.startsWith "checked ")),
    ("demand: the source refusal in place of the scanner's limit", 15,
      atDemand .unchecked .llvm fun _ => .answer overLimit.unchecked,
      (· == "unchecked llvm refusal")),
    ("demand: the scanner's limit for a literal at the limit", 14,
      atDemand .checked .lcb fun _ => .cutoff 2 (Exhaustive.scannerLimitLine limit rule place path),
      (· == "checked lcb refusal")),
    ("demand: another LCB resource at the limit", 12,
      atDemand .checked .lcb fun _ => .cutoff 2 (Exhaustive.backendLimitLine "LCB" "values" 488 480),
      (· == "checked lcb refusal"))]
  for (name, index, plant, expected) in cases do
    let seed := seeded index
    let input := generate seed
    let found := (← IO.ofExcept (compareCase input (boundsOf seed) plant)).found
    unless !found.isEmpty && found.all (expected ·.subject) do
      fail s!"control {name} ({seed.text}): reported {found.map fun d => s!"{d.subject}: {d.detail}"}"
  -- A planted discrepancy goes through the reporting path: it shrinks, under the same comparison,
  -- to the smallest return the plant still changes, and its record keeps the original.
  let seed := seeded 5
  let original := generate seed
  let plant := onlyAt .checked .llvm "BIR" fun | .returned s e => .returned (if s == 0 then s else s + 1) e | o => o
  let some first := (← IO.ofExcept (compareCase original (boundsOf seed) plant)).found.head?
    | fail s!"control shrink ({seed.text}): the plant is not reported"
  let minimized ← shrink original fun candidate => do
    return (← IO.ofExcept (compareCase candidate {} plant)).found.any (·.key == first.key)
  unless minimized.expected == .exit 1 && minimized.weight < original.weight do
    fail s!"control shrink ({seed.text}): shrunk to {repr minimized.expected}"
  IO.println s!"Slice 0 corpus: {cases.length + 1} planted controls caught"

private def run : IO Unit := do
  Slice0Fuzz.run ["self-test"]
  controls
  let started ← IO.monoMsNow
  let mut coverage : Lean.NameMap Nat := {}
  let mut inputs := 0
  let mut declined : List (String × String) := []
  let mut failures : List String := []
  for index in [:caseCount] do
    let seed : Seed := ⟨20261207, index⟩
    let case_ := generate seed
    coverage := countCoverage coverage case_
    for (suffix, input) in inputsOf case_ do
      inputs := inputs + 1
      let judged ← match compareCase input (boundsOf seed) with
        | .ok judged => pure judged
        | .error why => fail s!"{seed.text}{suffix}: {why}"
      declined := declined ++ judged.declined.map (s!"{seed.text}{suffix}", ·)
      if let some first := judged.found.head? then
        say s!"DISCREPANCY {seed.text}{suffix}"
        for d in judged.found do say s!"  {d.subject}: {d.detail}"
        report seed input (boundsOf seed) {} first (failures.length < shrinkBudget)
        failures := failures ++ [s!"{seed.text}{suffix}"]
  let missing := requiredCoverage.filter fun tag => (coverage.find? (Lean.Name.mkSimple tag)).isNone
  IO.println s!"Slice 0 corpus: {caseCount} cases, {inputs} inputs, against the specification \
    in {((← IO.monoMsNow) - started)} ms"
  IO.println s!"declined at an LCB limit: {declined.length} {declined.map fun (k, s) => s!"{k} {s}"}"
  IO.println s!"coverage {(coverageJson coverage).compress}"
  unless missing.isEmpty do fail s!"the campaign misses coverage {missing}"
  unless failures.isEmpty do
    fail s!"{failures.length} inputs where the compiler and the specification differ: {failures}"
  IO.println "Slice 0 registered corpus agrees with the specification"

#eval run

end Slice0Fuzz.Gate
