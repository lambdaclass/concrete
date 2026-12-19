import Slice0
import Concrete.Stages
import Concrete.Driver.BuildRefusal
import Concrete.Backend.LCBLimits
import Concrete.Memory.Evaluate
import Concrete.BIR.Evaluate
import ConcreteChecks.Exhaustive.Expect
import ConcreteChecks.Exhaustive.Print

/-! The generated corpus against the specification.

Every case of the campaign, and the repaired program of every mutated case, is judged on both
backends, on both routes except where `boundsOf` restricts it. The specification's side is
`Exhaustive.specification`, the evaluator the exhaustive harness and the fixture inventory are
judged against, on the same source bytes. The compiler's side is `Driver.buildCarriers` on the x86-64
Linux profile: the checks of `concrete build` in their order, with the chain of the route (on the
checked route its refusal is `Driver.buildRefusal`, `Driver.buildCarriers_checked`; `concrete build`
does not run the unchecked route). That is the refusal rendered as `concrete build` prints it
(`Refusal.renderIn`, with its exit status), or else the evaluation of the registered run's Memory and
BIR carriers (`Driver.buildCarriers_built`; `Memory.Evaluate.evaluate`, `BIR.Evaluate.evaluate`, each
sound for its registered execution). A refusal is judged as the exhaustive harness judges a build's stderr
(`Exhaustive.printsRefusal`): its stage, rule and place. The emitted bytes are not run here.

The specification does not model the LCB backend's job limits. Where LCB reports an answer or stops
with exit 2, the gate measures the body the registered emitter makes of the run's BIR carrier
(`Driver.handoff`, then `Driver.production`'s `emit`) by the validator's own sizes and limits
(`Backend.LCBLimits.sizes`, exactly `BodySize`: `mem_sizes`). Where a size is above its limit and the
specification gives a return or a trap, the compiler must stop with one of those sizes
(`validateJob_sizes`: a job-limit refusal states one); anywhere else it must give the
specification's answer. Every other resource stop, the scanner's digit limit aside, is a
disagreement.

The generator's tree prediction is its own expectation: it must agree with the specification's
outcome class, and on the boundary chains with the LCB sizes above their limits (subject
`generator`). It never decides the verdict. -/
namespace Slice0Fuzz.Gate

open Concrete
set_option autoImplicit false

/-- The project-relative path every case is loaded at, by the compiler and by the specification. -/
private def path : String := "src/main.con"

/-- The step bound of both carrier evaluators. -/
private def fuel : Nat := 100000

/-- The target whose production profile the compiler runs at. -/
private def target : Backend.LCB.Target := .x86_64Linux

/-- The production profile of `backend` at the SSA work budget `ssaWork`. -/
private abbrev profileOf (backend : Interfaces.BackendKind) (ssaWork : Nat) : Interfaces.Profile :=
  Driver.productionProfile backend target ssaWork Driver.productionImageStackBytes

/-- A size of an LCB body the job validator limits: the resource, the body's size and the limit. -/
private abbrev Size := String × Nat × Nat

/-- What the compiler reports for a source on one route and backend: an evaluated carrier's return
or trap, or the exit status and the line `concrete build` prints when it stops. -/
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

/-- The sizes of an emitted LCB body; none on LLVM. -/
private def outputSizes : (backend : Interfaces.BackendKind) → (ssaWork : Nat) →
    Interfaces.BackendOutput (profileOf backend ssaWork) → List Size
  | .lcb, _, (output : Interfaces.LCBInput _) => Backend.LCBLimits.sizes output.body
  | .llvm, _, _ => []

/-- One route and backend of the compiler on a source: its observations by carrier (`refusal` when
it stops), and the sizes of the LCB body its run emits. Where it reports an answer that body is the
run's output; where it stops with exit 2 after the run reached the emitter, it is the output of the
registered emitter before its job validation (`Driver.production`'s `emit`, `EmitsLCB`) on the BIR
carrier the run handed it (`Driver.Built.refused`, `Driver.handoff`). A source refusal reaches no
body. -/
private structure Run where
  observed : List (String × Observed)
  sizes : List Size

/-- The compiler on `input`, on `route` and `backend`, at the SSA work budget `ssaWork`. An error is a
carrier its evaluator gives no hosted observation. -/
private def observe (backend : Interfaces.BackendKind) (route : Interfaces.Route) (ssaWork : Nat)
    (input : Stages.Input) : Except String Run := do
  let src := input.stageSource
  match Driver.buildCarriers backend target ssaWork Driver.productionImageStackBytes route input with
  | .refused r handoff =>
    let sizes := match handoff, r.exitCode == 2 with
      | some h, true =>
        match (Driver.production (profileOf backend ssaWork)).emit h.bir with
        | .ok output => outputSizes backend ssaWork output
        | .error _ => []
      | _, _ => []
    return ⟨[("refusal", .stopped r.exitCode.toNat ((r.renderIn { source := some src }).push '\n'))], sizes⟩
  | .built c =>
    return ⟨[("Memory", ← Observed.ofHosted "Memory" (Memory.Evaluate.evaluate c.memory fuel)),
      ("BIR", ← Observed.ofHosted "BIR" (BIR.Evaluate.evaluate c.bir fuel))],
      outputSizes backend ssaWork c.output⟩

/-- Where the scanner stops (`Exhaustive.scannerCutoff`): its limit, the rule that cites it and the place. -/
private abbrev Scanner := Nat × ConcreteSpec.Core.RuleId × Exhaustive.Place

/-- The specification's side of a source: its answer on each route, and where the scanner stops. -/
private structure Spec where
  checked : Exhaustive.Expected
  unchecked : Exhaustive.Expected
  scanner : Option Scanner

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

/-- What the compiler must report on a route and backend. -/
private inductive Demand where
  /-- The specification's answer. -/
  | answer (expected : Exhaustive.Expected)
  /-- A resource limit stops the build before it has an answer: exit 2 and one of these lines. -/
  | cutoff (lines : List String)

private def Demand.render : Demand → String
  | .answer e => e.render
  | .cutoff lines => s!"stops, exit 2, one of {lines.map String.quote}"

private def Demand.kind : Demand → String
  | .answer (.exit _) => "exit" | .answer (.trap ..) => "trap" | .answer (.refuse ..) => "refuse"
  | .answer (.gap _) => "gap" | .cutoff .. => "cutoff"

/-- The sizes above their limits. -/
private def over (sizes : List Size) : List Size := sizes.filter fun (_, measured, limit) => limit < measured

/-- The scanner stops first, whatever follows. A size of the LCB body above its limit stops a
program the specification gives a return or a trap on the route, at one of the sizes above their
limits. Anything else must be the specification's answer. -/
private def demandOf (spec : Spec) (route : Interfaces.Route) (backend : Interfaces.BackendKind)
    (sizes : List Size) : Demand :=
  match spec.scanner with
  | some (n, rule, place) => .cutoff [Exhaustive.scannerLimitLine n rule place path]
  | none =>
    let line := fun ((resource, measured, limit) : Size) =>
      Exhaustive.backendLimitLine (backendName backend).toUpper resource measured limit
    match spec.on route, over sizes with
    | .exit _, s :: rest | .trap .., s :: rest => .cutoff ((s :: rest).map line)
    | e, _ => .answer e

/-- Whether the compiler's observation is what the demand says. A gap matches nothing. -/
private def Demand.judge : Demand → Observed → Bool
  | .answer (.exit n), .returned s e => s == n && e.isEmpty
  | .answer (.trap n bytes), .trapped s e => s == n && e.data == bytes.data
  | .answer (.refuse stage rule a b l c), .stopped 1 line =>
    Exhaustive.printsRefusal stage rule a b l c path line
  | .cutoff lines, .stopped 2 line => lines.contains line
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
`ROUTE BACKEND CARRIER` (`place` its route and backend), or `generator`. `key` is what a shrunk
candidate must reproduce. -/
private structure Discrepancy where
  subject : String
  place : Option (Interfaces.Route × Interfaces.BackendKind)
  key : String
  detail : String

/-- An LCB limit stop the gate accepted: the subject, the sizes above their limits, and the line. -/
private structure LimitStop where
  subject : String
  predicted : List Size
  line : String

/-- A planted error: a change to one input of the comparison, a real result of one side or what
the gate measures, before the comparison judges it. -/
private structure Plant where
  /-- The compiler's observations on a route and backend. -/
  compiler : Interfaces.Route → Interfaces.BackendKind → List (String × Observed) →
    List (String × Observed) := fun _ _ o => o
  /-- The SSA work budget the compiler runs at on a route and backend. -/
  ssaWork : Interfaces.Route → Interfaces.BackendKind → Nat := fun _ _ => Driver.productionSSAWork
  /-- The LCB body's sizes on a route and backend. -/
  sizes : Interfaces.Route → Interfaces.BackendKind → List Size → List Size := fun _ _ s => s
  /-- The specification's answer on a route. -/
  spec : Interfaces.Route → Exhaustive.Expected → Exhaustive.Expected := fun _ e => e
  /-- Where the specification's scanner stops. -/
  scanner : Option Scanner → Option Scanner := id

private def routes : List Interfaces.Route := [.checked, .unchecked]
private def backends : List Interfaces.BackendKind := [.lcb, .llvm]

/-- What the gate knows of a case before it runs it: the routes the compiler is run on, and on the
boundary chains the LCB size above its limit that the generator predicts on the checked route
(`some none`: none). -/
private structure Bounds where
  routes : List Interfaces.Route := routes
  chain : Option (Option Size) := none

/-- The judged result of a case: its discrepancies, and the LCB limit stops it accepted. -/
private structure Judged where
  found : List Discrepancy := []
  stops : List LimitStop := []

/-- Compare the compiler with the specification on `input`, on the routes of `bounds`, on `only`'s
route and backend if it is given (`some none`: on none). The specification is asked on both routes
whatever `bounds` say. An error is a case neither side can be judged on: a path the loader refuses,
a file the specification's reader cannot decide, a carrier its evaluator does not finish. -/
private def compareCase (input : Input) (bounds : Bounds) (plant : Plant := {})
    (only : Option (Option (Interfaces.Route × Interfaces.BackendKind)) := none) : Except String Judged := do
  let bytes := input.source
  let loaded ← (Stages.Input.load path bytes).mapError (·.message)
  let spec ← specify bytes
  let mut judged : Judged := {}
  let generator (detail : String) : Discrepancy := ⟨"generator", none, "generator", detail⟩
  unless agreesWithGenerator input.expected spec do
    judged := { judged with found := [generator s!"predicted {repr input.expected}; \
      specification: checked {spec.checked.render}, unchecked {spec.unchecked.render}, \
      scanner {spec.scanner.isSome}"] }
  let planted : Spec := ⟨plant.spec .checked spec.checked, plant.spec .unchecked spec.unchecked,
    plant.scanner spec.scanner⟩
  for route in bounds.routes do
    for backend in backends do
      unless only.all (· == some (route, backend)) do continue
      let run ← observe backend route (plant.ssaWork route backend) loaded
      let sizes := plant.sizes route backend run.sizes
      if let (.checked, .lcb, some chain) := (route, backend, bounds.chain) then
        unless (match chain with | none => (over sizes).isEmpty | some s => (over sizes).contains s) do
          judged := { judged with found := judged.found ++ [generator s!"predicted the LCB size \
            {repr chain} above its limit; the body's sizes above their limits {repr (over sizes)}"] }
      let demand := demandOf planted route backend sizes
      for (carrier, o) in plant.compiler route backend run.observed do
        let subject := s!"{routeName route} {backendName backend} {carrier}"
        if demand.judge o then
          if let (.cutoff _, none, .stopped _ line) := (demand, planted.scanner, o) then
            judged := { judged with stops := judged.stops ++ [⟨subject, over sizes, line⟩] }
        else
          judged := { judged with found := judged.found ++ [⟨subject, some (route, backend),
            s!"{subject}: {demand.kind} / {o.kind}", s!"specification {demand.render}; compiler {o.render}"⟩] }
  return judged

/-- The boundary chains (`witnesses` 10 to 13), 120 to 123 additions. On the checked route each
nonoverflowing addition lowers to four LCB definitions and values, so from 121 additions a size is
above its limit; the generator predicts which one the validator reports. The compiler runs them on
the checked route only: on the unchecked route each stops at the SSA work limit after about 37 s in
this gate (ISS-0196), which the exhaustive harness's inventory checks (`lcb_value_limit.con`). -/
private def boundsOf (seed : Seed) : Bounds :=
  if seed.campaign != 20261207 || seed.index < 10 || seed.index > 13 then {} else
  { routes := [.checked]
    chain := some <| match seed.index with
      | 11 => some ("definitions", 484, 480)
      | 12 => some ("definitions", 488, 480)
      | 13 => some ("values", 492, 488)
      | _ => none }

/-- The number of cases of the gate's campaign. -/
private def caseCount : Nat := 200

/-- How long after the gate starts shrinking stops (ms), so that every record is printed within the
gate's 180 s bound. -/
private def shrinkDeadline : Nat := 160000

/-- The inputs judged for a case: the case, and the repaired program of a mutated case. -/
private def inputsOf (seed : Seed) : List (Key × Input) :=
  let case_ := generate seed
  ({ seed }, case_) :: (case_.repaired.map fun input => (⟨seed, true⟩, input)).toList

private def fail {α : Type} (message : String) : IO α := throw (IO.userError message)

/-- Write a line to the process's stderr now. `#eval` holds back what `IO.eprintln` writes until
the command ends, and a gate stopped by its time bound must still have printed its discrepancies. -/
private def say (line : String) : IO Unit := do
  let h ← IO.FS.Handle.mk "/dev/stderr" .append
  h.putStrLn line
  h.flush

/-- Shrink a discrepancy under the same comparison, judging each candidate on the discrepancy's
route and backend alone, on the routes of the case's bounds, until `deadline` (monotonic ms). Print
its replay record and return it, with whether shrinking was stopped by the deadline. Every candidate
kept reproduces the discrepancy, so a stopped shrink still gives a replay case. -/
private def report (key : Key) (input : Input) (bounds : Bounds) (plant : Plant)
    (first : Discrepancy) (deadline : Nat) : IO (Lean.Json × Bool) := do
  let stopped ← IO.mkRef false
  let minimized ← shrink input fun candidate => do
    if candidate.source.data != input.source.data && (← IO.monoMsNow) >= deadline then
      stopped.set true
      return false
    -- The case keeps its bounds; a smaller program is no boundary chain, and keeps only the routes.
    let bounds' := if candidate.source.data == input.source.data then bounds else { routes := bounds.routes }
    let judged ← IO.ofExcept (compareCase candidate bounds' plant (some first.place))
    return judged.found.any (·.key == first.key)
  let record := caseRecord key input (some minimized)
  say s!"  record {record.compress}"
  if ← stopped.get then say "  shrinking stopped at the gate's deadline; the record holds the smallest case found"
  return (record, ← stopped.get)

/-- The judged run of a campaign case's input, for the controls. -/
private def judgeAt (index : Nat) (plant : Plant) : IO Judged := do
  let seed : Seed := ⟨20261207, index⟩
  IO.ofExcept (compareCase (generate seed) (boundsOf seed) plant)

/-- A real run of the compiler on a campaign case, on one route and backend. -/
private def runAt (index : Nat) (route : Interfaces.Route) (backend : Interfaces.BackendKind) : IO Run := do
  let loaded ← IO.ofExcept ((Stages.Input.load path (generate ⟨20261207, index⟩).source).mapError (·.message))
  IO.ofExcept (observe backend route Driver.productionSSAWork loaded)

/-- The planted controls: each changes one input of the comparison on one real case, and the
comparison must report exactly the planted subjects (none for a control that must pass). The
replacements are real results: another case's observations or sizes, or the compiler's run at
another SSA work budget, or a real result changed in one field. Then planted discrepancies go
through `report` and must come back as records that replay and shrink. -/
private def controls (deadline : Nat) : IO Nat := do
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
  let at_ (route : Interfaces.Route) (backend : Interfaces.BackendKind) (r : Interfaces.Route)
      (b : Interfaces.BackendKind) : Bool := r == route && b == backend
  let onlyAt (route : Interfaces.Route) (backend : Interfaces.BackendKind) (carrier : String)
      (change : Observed → Observed) : Plant :=
    { compiler := fun r b os => if at_ route backend r b then
        os.map fun (c, o) => (c, if c == carrier then change o else o) else os }
  let replaced (route : Interfaces.Route) (backend : Interfaces.BackendKind)
      (donor : List (String × Observed)) : Plant :=
    { compiler := fun r b os => if at_ route backend r b then donor else os }
  let atRoute (route : Interfaces.Route) (change : Exhaustive.Expected → Exhaustive.Expected) : Plant :=
    { spec := fun r e => if r == route then change e else e }
  let returnPlusOne : Observed → Observed
    | .returned s e => .returned (if s == 0 then s else s + 1) e | o => o
  -- Real results of other cases: case 13's and case 12's checked LCB limit stops, case 10's
  -- checked LCB returns, case 13's checked LCB body, case 15's scanner cutoff.
  let run13 ← runAt 13 .checked .lcb
  let stop13 := run13.observed
  let stop12 := (← runAt 12 .checked .lcb).observed
  let returns10 := (← runAt 10 .checked .lcb).observed
  let sizes13 := run13.sizes
  let some scanner15 := (← IO.ofExcept (specify (generate ⟨20261207, 15⟩).source)).scanner
    | fail "case 15 has no scanner cutoff"
  let all (carrier : String) : List String :=
    (routes.flatMap fun r => backends.map fun b => s!"{routeName r} {backendName b} {carrier}")
  let both (route : Interfaces.Route) (carriers : List String) : List String :=
    backends.flatMap fun b => carriers.map fun c => s!"{routeName route} {backendName b} {c}"
  -- (name, case, plant, exactly the subjects it must be reported on)
  let cases : List (String × Nat × Plant × List String) := [
    ("compiler: another return status", 45,
      onlyAt .checked .lcb "Memory" fun | .returned s e => .returned (s + 1) e | o => o,
      ["checked lcb Memory"]),
    ("compiler: another trap line", 6,
      onlyAt .unchecked .llvm "BIR" fun | .trapped s e => .trapped s (e.extract 0 (e.size - 1)) | o => o,
      ["unchecked llvm BIR"]),
    ("compiler: another trap status", 6,
      onlyAt .unchecked .lcb "Memory" fun | .trapped s e => .trapped (s + 1) e | o => o,
      ["unchecked lcb Memory"]),
    ("compiler: another refusal span", 30,
      onlyAt .checked .llvm "refusal" fun | .stopped n line => .stopped n (shiftStop line) | o => o,
      ["checked llvm refusal"]),
    ("compiler: another rule revision", 30,
      onlyAt .unchecked .lcb "refusal" fun | .stopped n line => .stopped n (reviseCited line) | o => o,
      ["unchecked lcb refusal"]),
    ("compiler: a source refusal at exit 2", 20,
      onlyAt .checked .lcb "refusal" fun | .stopped _ line => .stopped 2 line | o => o,
      ["checked lcb refusal"]),
    ("compiler: a limit stop at exit 1", 13,
      onlyAt .checked .lcb "refusal" fun | .stopped _ line => .stopped 1 line | o => o,
      ["checked lcb refusal"]),
    ("compiler: an LLVM stop at an SSA work budget of 1, in place of a return", 45,
      { ssaWork := fun r b => if at_ .unchecked .llvm r b then 1 else Driver.productionSSAWork },
      ["unchecked llvm refusal"]),
    ("compiler: case 13's LCB limit stop in place of a return", 45, replaced .checked .lcb stop13,
      ["checked lcb refusal"]),
    ("compiler: case 12's LCB limit stop in place of case 13's", 13, replaced .checked .lcb stop12,
      ["checked lcb refusal"]),
    ("compiler: case 10's returns past case 13's LCB limit", 13, replaced .checked .lcb returns10,
      ["checked lcb Memory", "checked lcb BIR"]),
    ("limit: a stop where no size is above its limit", 36,
      { sizes := fun r b s => if at_ .unchecked .lcb r b then s.map fun (n, m, l) => (n, min m l, l) else s },
      ["unchecked lcb refusal"]),
    ("limit: case 13's stop and body on a program the specification refuses", 30,
      { replaced .unchecked .lcb stop13 with sizes := fun r b s => if at_ .unchecked .lcb r b then sizes13 else s },
      ["unchecked lcb refusal"]),
    ("limit: the scanner's cutoff before case 13's LCB body (must pass)", 15,
      { sizes := fun _ b s => if b == .lcb then sizes13 else s }, []),
    ("specification: another return value", 45,
      atRoute .checked fun | .exit n => .exit (n + 1) | e => e, both .checked ["Memory", "BIR"]),
    ("specification: another trap line", 6,
      atRoute .unchecked fun | .trap n b => .trap n (b.extract 0 (b.size - 1)) | e => e,
      both .unchecked ["Memory", "BIR"]),
    ("specification: another refusal column", 30,
      atRoute .checked fun | .refuse s r a b l c => .refuse s r a b l (c + 1) | e => e,
      both .checked ["refusal"]),
    ("specification: another rule revision", 30,
      atRoute .unchecked fun | .refuse s r a b l c => .refuse s (nextRevision r) a b l c | e => e,
      both .unchecked ["refusal"]),
    ("specification: the lexical stage in place of encoding", 16,
      atRoute .checked fun | .refuse .encoding r a b l c => .refuse .lex r a b l c | e => e,
      both .checked ["refusal"]),
    ("specification: no scanner cutoff for a literal past the limit", 15,
      { scanner := fun _ => none }, all "refusal"),
    ("specification: case 15's scanner cutoff for a literal at the limit", 14,
      { scanner := fun _ => some scanner15 }, all "refusal")]
  for (name, index, plant, expected) in cases do
    let found := (← judgeAt index plant).found
    let subjects := (found.map (·.subject)).mergeSort
    unless subjects == expected.mergeSort do
      fail s!"control {name} (case {index}): reported {found.map fun d => s!"{d.subject}: {d.detail}"}"
  -- The reporting path: a wrong nonzero return, planted on a case and on a mutated case's repaired
  -- program, comes back as a record whose key replays the input and whose shrunk case is the
  -- smallest return the plant still changes. On a boundary chain, which shrinks one addition at a
  -- time, a deadline already past stops shrinking at once: the record holds the case itself.
  let plant := onlyAt .checked .llvm "BIR" returnPlusOne
  let repaired := (generate ⟨20261207, 102⟩).repaired
  let reports : List (Key × Option Input × Bool) := [
    ({ seed := ⟨20261207, 5⟩ }, some (generate ⟨20261207, 5⟩), false),
    (⟨⟨20261207, 102⟩, true⟩, repaired, false),
    ({ seed := ⟨20261207, 12⟩ }, some (generate ⟨20261207, 12⟩), true)]
  for (key, input, late) in reports do
    let some input := input | fail s!"control report ({key.text}): no input"
    let bounds := boundsOf key.seed
    let some first := (← IO.ofExcept (compareCase input bounds plant)).found.head?
      | fail s!"control report ({key.text}): the plant is not reported"
    let (record, stopped) ← report key input bounds plant first (if late then 0 else deadline)
    let replayed := (record.getObjValAs? String "seed").toOption.bind Key.parse |>.bind Key.input
    let shrunk := if late then record.getObjValD "minimizedSource" == record.getObjValD "source"
      else record.getObjValD "minimizedExpected" ==
        Lean.Json.mkObj [("class", Lean.toJson "exit"), ("value", Lean.toJson (1 : Nat))]
    unless stopped == late && replayed.map (·.source.data) == some input.source.data && shrunk do
      fail s!"control report ({key.text}): record {record.compress}"
  return cases.length + 3

private def run : IO Unit := do
  let started ← IO.monoMsNow
  let deadline := started + shrinkDeadline
  Slice0Fuzz.run ["self-test"]
  IO.println s!"Slice 0 corpus: {← controls deadline} planted controls caught"
  let campaign ← IO.monoMsNow
  let mut coverage : Lean.NameMap Nat := {}
  let mut inputs := 0
  let mut stops : List (Key × LimitStop) := []
  let mut failures : List (Key × Input × Bounds × Discrepancy) := []
  for index in [:caseCount] do
    let seed : Seed := ⟨20261207, index⟩
    coverage := countCoverage coverage (generate seed)
    for (key, input) in inputsOf seed do
      inputs := inputs + 1
      let judged ← match compareCase input (boundsOf seed) with
        | .ok judged => pure judged
        | .error why => fail s!"{key.text}: {why}"
      stops := stops ++ judged.stops.map (key, ·)
      if let some first := judged.found.head? then
        say s!"DISCREPANCY {key.text}"
        for d in judged.found do say s!"  {d.subject}: {d.detail}"
        failures := failures ++ [(key, input, boundsOf seed, first)]
  let missing := requiredCoverage.filter fun tag => (coverage.find? (Lean.Name.mkSimple tag)).isNone
  IO.println s!"Slice 0 corpus: {caseCount} cases, {inputs} inputs, against the specification \
    in {((← IO.monoMsNow) - campaign)} ms"
  IO.println s!"LCB limit stops, each at a size of the emitted body above its limit: {stops.length}"
  for (key, s) in stops do
    IO.println s!"  {key.text} {s.subject}: predicted {s.predicted.map fun (r, m, l) => s!"{r} {m} > {l}"}; \
      observed {(s.line.replace "\n" "").quote}"
  IO.println s!"coverage {(coverageJson coverage).compress}"
  unless missing.isEmpty do fail s!"the campaign misses coverage {missing}"
  unless failures.isEmpty do
    for (key, input, bounds, first) in failures do
      say s!"REPLAY {key.text} ({first.subject})"
      let _ ← report key input bounds {} first deadline
    fail s!"{failures.length} inputs where the compiler and the specification differ: \
      {failures.map (·.1.text)}"
  IO.println "Slice 0 registered corpus agrees with the specification"

#eval run

end Slice0Fuzz.Gate
