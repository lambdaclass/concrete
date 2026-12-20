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
checked route its refusal is, by definition, `Driver.buildRefusal`; `concrete build` does not run the
unchecked route). That is the refusal rendered as `concrete build` prints it (`Refusal.renderIn`, with
its exit status), or else the evaluation of the registered run's Memory and BIR carriers
(`Driver.buildCarriers_built`; `Memory.Evaluate.evaluate`, `BIR.Evaluate.evaluate`, each sound for its
registered execution). A refusal is judged as the exhaustive harness judges a build's stderr
(`Exhaustive.printsRefusal`): its stage, rule and place. The emitted bytes are not run here.

The specification does not model the LCB backend's job limits. Where LCB reports an answer or stops
with exit 2, the gate measures the body the registered emitter makes of the run's BIR carrier
(`Driver.handoff`, then `Driver.production`'s `emit`; `Driver.carriers` is `handoff` and then the
emitter) by the validator's own sizes and limits (`Backend.LCBLimits.sizes`, exactly `BodySize`:
`mem_sizes`). Where a size is above its limit and the specification gives a return or a trap, the
compiler must stop with the line of the first size above its limit in the validator's order
(`firstAbove`; `validateJob_first`: a job-limit refusal states that size); anywhere else it must give
the specification's answer. Every other resource stop, the scanner's digit limit aside, is a
disagreement. The inputs that stop at an LCB limit are pinned (`expectedStops`).

The generator's tree prediction is checked as well, but the compiler is never judged against it: it
must agree with the specification's outcome class, and on the checked route of each boundary chain
with the first LCB size above its limit. A disagreement is a discrepancy under the subject
`generator`, and fails the gate like any other. -/
namespace Slice0Fuzz.Gate

open Concrete
set_option autoImplicit false

/-- The project-relative path every case is loaded at, by the compiler and by the specification. -/
private def path : String := "src/main.con"

/-- The step bound of both carrier evaluators. -/
private def stepBound : Nat := 100000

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

/-- The compiler on `input`, on `route` and `backend`, at the SSA work budget `ssaWork`, its carriers
evaluated within `steps` steps. An error is a carrier its evaluator gives no hosted observation. -/
private def observe (backend : Interfaces.BackendKind) (route : Interfaces.Route) (ssaWork : Nat)
    (input : Stages.Input) (steps : Nat := stepBound) : Except String Run := do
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
    return ⟨[("Memory", ← Observed.ofHosted "Memory" (Memory.Evaluate.evaluate c.memory steps)),
      ("BIR", ← Observed.ofHosted "BIR" (BIR.Evaluate.evaluate c.bir steps))],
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

/-- The line `concrete build` prints where `backend` stops at a size above its limit. -/
private def limitLine (backend : Interfaces.BackendKind) : Size → String
  | (resource, measured, limit) => Exhaustive.backendLimitLine (backendName backend).toUpper resource measured limit

/-- What the compiler must report on a route and backend. -/
private inductive Demand where
  /-- The specification's answer. -/
  | answer (expected : Exhaustive.Expected)
  /-- A resource limit stops the build before it has an answer: exit 2 and this line. -/
  | cutoff (line : String)

private def Demand.render : Demand → String
  | .answer e => e.render
  | .cutoff line => s!"stops, exit 2, {line.quote}"

private def Demand.kind : Demand → String
  | .answer (.exit _) => "exit" | .answer (.trap ..) => "trap" | .answer (.refuse ..) => "refuse"
  | .answer (.gap _) => "gap" | .cutoff .. => "cutoff"

/-- The scanner stops first, whatever follows. A size of the LCB body above its limit stops a
program the specification gives a return or a trap on the route, at the first size above its limit
in the validator's order (`Backend.LCBLimits.firstAbove`, `validateJob_first`). Anything else must
be the specification's answer. -/
private def demandOf (spec : Spec) (route : Interfaces.Route) (backend : Interfaces.BackendKind)
    (sizes : List Size) : Demand :=
  match spec.scanner with
  | some (n, rule, place) => .cutoff (Exhaustive.scannerLimitLine n rule place path)
  | none =>
    match spec.on route, Backend.LCBLimits.firstAbove sizes with
    | .exit _, some s | .trap .., some s => .cutoff (limitLine backend s)
    | e, _ => .answer e

/-- Whether the compiler's observation is what the demand says. A gap matches nothing. -/
private def Demand.judge : Demand → Observed → Bool
  | .answer (.exit n), .returned s e => s == n && e.isEmpty
  | .answer (.trap n bytes), .trapped s e => s == n && e.data == bytes.data
  | .answer (.refuse stage rule a b l c), .stopped 1 line =>
    Exhaustive.printsRefusal stage rule a b l c path line
  | .cutoff expected, .stopped 2 line => line == expected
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
`ROUTE BACKEND CARRIER`, or `generator`; `place` is the route and backend the comparison must run
to show it (none: the specification alone). `key` is what a shrunk candidate must reproduce.
`caseOnly`: only the case's own bounds can show it (a boundary chain's predicted size), so no
smaller candidate reproduces it. -/
private structure Discrepancy where
  subject : String
  place : Option (Interfaces.Route × Interfaces.BackendKind)
  key : String
  detail : String
  caseOnly : Bool := false

/-- An LCB limit stop the gate accepted: the subject, the first size above its limit, and the line. -/
private structure LimitStop where
  subject : String
  predicted : Size
  line : String

/-- A planted error: a change to one input of the comparison, a real result of one side or what
the gate measures, before the comparison judges it. Each field changes the gate's own value. -/
private structure Plant where
  /-- The compiler's observations of an input on a route and backend. -/
  compiler : Input → Interfaces.Route → Interfaces.BackendKind → List (String × Observed) →
    List (String × Observed) := fun _ _ _ o => o
  /-- The SSA work budget the compiler runs at on a route and backend (the gate's:
  `Driver.productionSSAWork`). -/
  ssaWork : Interfaces.Route → Interfaces.BackendKind → Nat → Nat := fun _ _ n => n
  /-- The LCB body's sizes of an input on a route and backend. -/
  sizes : Input → Interfaces.Route → Interfaces.BackendKind → List Size → List Size := fun _ _ _ s => s
  /-- The specification's answer on a route. -/
  spec : Interfaces.Route → Exhaustive.Expected → Exhaustive.Expected := fun _ e => e
  /-- Where the specification's scanner stops. -/
  scanner : Option Scanner → Option Scanner := id
  /-- The step bound of both carrier evaluators on an input (the gate's: `stepBound`). -/
  steps : Input → Nat → Nat := fun _ n => n

/-- `p` planted over `base`: each field changes what `base` made of the gate's value. A control's
plant goes over the regression the orchestration check injects into the whole gate. -/
private def Plant.over (p base : Plant) : Plant where
  compiler i r b os := p.compiler i r b (base.compiler i r b os)
  ssaWork r b n := p.ssaWork r b (base.ssaWork r b n)
  sizes i r b s := p.sizes i r b (base.sizes i r b s)
  spec r e := p.spec r (base.spec r e)
  scanner s := p.scanner (base.scanner s)
  steps i n := p.steps i (base.steps i n)

private def routes : List Interfaces.Route := [.checked, .unchecked]
private def backends : List Interfaces.BackendKind := [.lcb, .llvm]

/-- What the gate knows of a case before it runs it: the routes the compiler is run on, and on the
boundary chains the first LCB size above its limit that the generator predicts on the checked route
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
  unless agreesWithGenerator input.expected spec do
    judged := { judged with found := [{
      subject := "generator", place := none, key := "generator class",
      detail := s!"predicted {repr input.expected}; specification: checked {spec.checked.render}, \
        unchecked {spec.unchecked.render}, scanner {spec.scanner.isSome}" }] }
  let planted : Spec := ⟨plant.spec .checked spec.checked, plant.spec .unchecked spec.unchecked,
    plant.scanner spec.scanner⟩
  for route in bounds.routes do
    for backend in backends do
      unless only.all (· == some (route, backend)) do continue
      let run ← observe backend route (plant.ssaWork route backend Driver.productionSSAWork) loaded
        (plant.steps input stepBound)
      let sizes := plant.sizes input route backend run.sizes
      let first := Backend.LCBLimits.firstAbove sizes
      if let (.checked, .lcb, some chain) := (route, backend, bounds.chain) then
        unless first == chain do
          judged := { judged with found := judged.found ++ [{
            subject := "generator", place := some (route, backend), key := "generator lcb-size",
            caseOnly := true,
            detail := s!"predicted the first LCB size above its limit {repr chain}; the body's {repr first}" }] }
      let demand := demandOf planted route backend sizes
      for (carrier, o) in plant.compiler input route backend run.observed do
        let subject := s!"{routeName route} {backendName backend} {carrier}"
        if demand.judge o then
          if let (.cutoff _, none, some size, .stopped _ line) := (demand, planted.scanner, first, o) then
            judged := { judged with stops := judged.stops ++ [⟨subject, size, line⟩] }
        else
          judged := { judged with found := judged.found ++ [{
            subject, place := some (route, backend), key := s!"{subject}: {demand.kind} / {o.kind}",
            detail := s!"specification {demand.render}; compiler {o.render}" }] }
  return judged

/-- The boundary chains (`witnesses` 10 to 13), 120 to 123 additions. On the checked route each
nonoverflowing addition lowers to four LCB definitions and values, so from 121 additions a size is
above its limit; the generator predicts the first one in the validator's order, the one it reports. The compiler runs them on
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

/-- The LCB limit stops the campaign accepts, in campaign order: the input's key, the subject and the
first size above its limit, as the campaign of 2026-12-19 gave them: the three checked boundary chains
that are above a limit, and 23 inputs on the unchecked route (ISS-0207). An input whose stops change,
in which inputs stop or at which resource, fails the gate with its record. -/
private def expectedStops : List (String × String × String) := [
    ("slice0-v2:20261207:11", "checked lcb refusal", "definitions"),
    ("slice0-v2:20261207:12", "checked lcb refusal", "definitions"),
    ("slice0-v2:20261207:13", "checked lcb refusal", "values"),
    ("slice0-v2:20261207:36", "unchecked lcb refusal", "values"),
    ("slice0-v2:20261207:41", "unchecked lcb refusal", "values"),
    ("slice0-v2:20261207:46:repaired", "unchecked lcb refusal", "values"),
    ("slice0-v2:20261207:77", "unchecked lcb refusal", "values"),
    ("slice0-v2:20261207:78", "unchecked lcb refusal", "values"),
    ("slice0-v2:20261207:89:repaired", "unchecked lcb refusal", "values"),
    ("slice0-v2:20261207:98", "unchecked lcb refusal", "values"),
    ("slice0-v2:20261207:109", "unchecked lcb refusal", "blocks"),
    ("slice0-v2:20261207:113", "unchecked lcb refusal", "blocks"),
    ("slice0-v2:20261207:114:repaired", "unchecked lcb refusal", "blocks"),
    ("slice0-v2:20261207:116:repaired", "unchecked lcb refusal", "values"),
    ("slice0-v2:20261207:123", "unchecked lcb refusal", "values"),
    ("slice0-v2:20261207:127:repaired", "unchecked lcb refusal", "values"),
    ("slice0-v2:20261207:135", "unchecked lcb refusal", "values"),
    ("slice0-v2:20261207:140", "unchecked lcb refusal", "values"),
    ("slice0-v2:20261207:142", "unchecked lcb refusal", "blocks"),
    ("slice0-v2:20261207:143", "unchecked lcb refusal", "values"),
    ("slice0-v2:20261207:149:repaired", "unchecked lcb refusal", "values"),
    ("slice0-v2:20261207:159:repaired", "unchecked lcb refusal", "values"),
    ("slice0-v2:20261207:176:repaired", "unchecked lcb refusal", "values"),
    ("slice0-v2:20261207:183", "unchecked lcb refusal", "values"),
    ("slice0-v2:20261207:188", "unchecked lcb refusal", "values"),
    ("slice0-v2:20261207:191", "unchecked lcb refusal", "definitions")]

/-- How long after the gate starts shrinking stops (ms), so that the gate ends within its 180 s bound
with a record for every failing input. The start is the moment `Gate.lean` starts
(`SLICE0_GATE_STARTED`), after Lean has loaded it, or else the moment this file's `run` starts. -/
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

/-- Why an input failed: a discrepancy (the first the comparison reported), an error that left it
unjudged, or LCB limit stops the comparison accepted that are not the input's pinned ones
(`expectedStops`). -/
private inductive Failure where
  | differs (first : Discrepancy)
  | unjudged (why : String)
  | unpinned (why : String)

private def Failure.label : Failure → String
  | .differs d => d.subject | .unjudged _ => "unjudged" | .unpinned _ => "LCB limit stops"

/-- How a failure's record was made: shrunk to a local minimum; stopped at the gate's deadline (the
record holds the smallest case found by then, the case itself if the deadline had passed); or not
shrunk, because the input was not judged, its failure is its limit stops, or the comparison
restricted to the discrepancy's route and backend did not reproduce it (the record holds the case
itself). -/
private inductive Shrunk where
  | minimal
  | deadline
  | unshrunk (why : String)

/-- Which of the three ways a record was made, its reason aside, for the controls. -/
private def Shrunk.kind : Shrunk → Nat
  | .minimal => 0 | .deadline => 1 | .unshrunk _ => 2

/-- The smallest case `report` finds for a failure, and how. -/
private def minimize (input : Input) (bounds : Bounds) (plant : Plant) (failure : Failure)
    (deadline : Option Nat) : IO (Input × Shrunk) := do
  let first ← match failure with
    | .differs first => pure first
    | .unjudged _ => return (input, .unshrunk "the input was not judged")
    | .unpinned _ => return (input, .unshrunk "the comparison agreed; its LCB limit stops are not the pinned ones")
  let passed : IO Bool := return deadline.any ((← IO.monoMsNow) >= ·)
  if ← passed then return (input, .deadline)
  let stopped ← IO.mkRef false
  let stillFails (candidate : Input) : IO Bool := do
    let original := candidate.source.data == input.source.data
    if !original && first.caseOnly then return false
    if !original && (← passed) then
      stopped.set true
      return false
    -- The case keeps its bounds; a smaller program is no boundary chain, and keeps only the routes.
    let bounds' := if original then bounds else { routes := bounds.routes }
    match compareCase candidate bounds' plant (some first.place) with
    | .ok judged => return judged.found.any (·.key == first.key)
    | .error _ => return false
  try
    let minimized ← shrink input stillFails
    return (minimized, if ← stopped.get then .deadline else .minimal)
  catch e =>
    return (input, .unshrunk s!"the comparison on {first.subject} alone does not reproduce it ({e})")

/-- The record of a failing input, printed and returned with how it was made. A discrepancy is
shrunk under the same comparison: each candidate is judged on the discrepancy's route and backend
alone, on the routes of the case's bounds, and kept only if the comparison reports the same key; a
candidate the comparison cannot judge does not reproduce it. Shrinking stops at `deadline`
(monotonic ms; none: no deadline), and does not start after it. Every candidate kept reproduces the
discrepancy, so a stopped shrink still gives a replay case. This never throws, so every failure gets its record. -/
private def report (key : Key) (input : Input) (bounds : Bounds) (plant : Plant)
    (failure : Failure) (deadline : Option Nat) : IO (Lean.Json × Shrunk) := do
  let (minimized, shrunk) ← minimize input bounds plant failure deadline
  let record := caseRecord key input (some minimized)
  say s!"  record {record.compress}"
  match shrunk with
  | .minimal => pure ()
  | .deadline => say "  shrinking stopped at the gate's deadline; the record holds the smallest case found"
  | .unshrunk why => say s!"  not shrunk: {why}; the record holds the case itself"
  return (record, shrunk)

/-- Judge one input of the campaign: the LCB limit stops the comparison accepted, and its failure if
it has one, with every differing field printed at once. -/
private def examine (key : Key) (input : Input) (bounds : Bounds) (plant : Plant := {}) :
    IO (List LimitStop × Option Failure) := do
  match compareCase input bounds plant with
  | .error why =>
    say s!"UNJUDGED {key.text}: {why}"
    return ([], some (.unjudged why))
  | .ok judged =>
    let some first := judged.found.head? | return (judged.stops, none)
    say s!"DISCREPANCY {key.text}"
    for d in judged.found do say s!"  {d.subject}: {d.detail}"
    return (judged.stops, some (.differs first))

/-- The judged run of a campaign case's input, for the controls. -/
private def judgeAt (index : Nat) (plant : Plant) : IO Judged := do
  let seed : Seed := ⟨20261207, index⟩
  IO.ofExcept (compareCase (generate seed) (boundsOf seed) plant)

/-- A real run of the compiler on a campaign case, on one route and backend, under `base` (the
regression the orchestration check injects; none in the gate). -/
private def runAt (base : Plant) (index : Nat) (route : Interfaces.Route)
    (backend : Interfaces.BackendKind) : IO Run := do
  let input := generate ⟨20261207, index⟩
  let loaded ← IO.ofExcept ((Stages.Input.load path input.source).mapError (·.message))
  let run ← IO.ofExcept (observe backend route (base.ssaWork route backend Driver.productionSSAWork) loaded
    (base.steps input stepBound))
  return ⟨base.compiler input route backend run.observed, base.sizes input route backend run.sizes⟩

/-- The planted controls: each changes one input of the comparison on one real case, and the
comparison must report exactly the planted subjects (none for a control that must pass). The
replacements are real results: another case's observations or sizes, or the compiler's run at
another SSA work budget, or a real result changed in one field. Then planted discrepancies go
through `report` and must come back as records that replay and shrink. Every plant goes over `base`
(`Plant.over`), and the real results come from runs under it. Each control is a named check that
throws if it fails; making them throws if a real result they need cannot be had. -/
private def plantedControls (base : Plant) : IO (List (String × IO Unit)) := do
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
    { compiler := fun _ r b os => if at_ route backend r b then
        os.map fun (c, o) => (c, if c == carrier then change o else o) else os }
  let replaced (route : Interfaces.Route) (backend : Interfaces.BackendKind)
      (donor : List (String × Observed)) : Plant :=
    { compiler := fun _ r b os => if at_ route backend r b then donor else os }
  let atRoute (route : Interfaces.Route) (change : Exhaustive.Expected → Exhaustive.Expected) : Plant :=
    { spec := fun r e => if r == route then change e else e }
  let sizesAt (route : Interfaces.Route) (backend : Interfaces.BackendKind)
      (change : List Size → List Size) : Plant :=
    { sizes := fun _ r b s => if at_ route backend r b then change s else s }
  let returnPlusOne : Observed → Observed
    | .returned s e => .returned (if s == 0 then s else s + 1) e | o => o
  -- Real results of other cases: case 13's and case 12's checked LCB limit stops, case 10's
  -- checked LCB returns, case 13's and case 12's checked LCB bodies, case 15's scanner cutoff.
  let run13 ← runAt base 13 .checked .lcb
  let stop13 := run13.observed
  let run12 ← runAt base 12 .checked .lcb
  let stop12 := run12.observed
  let sizes12 := run12.sizes
  let returns10 := (← runAt base 10 .checked .lcb).observed
  let sizes13 := run13.sizes
  let some scanner15 := base.scanner (← IO.ofExcept (specify (generate ⟨20261207, 15⟩).source)).scanner
    | fail "case 15 has no scanner cutoff"
  -- Case 13's body is above two limits; the validator reports the first (values), not the second.
  let some second13 := ((sizes13.filter fun (_, measured, limit) => limit < measured).drop 1).head?
    | fail "case 13's body is not above two limits"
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
      { ssaWork := fun r b n => if at_ .unchecked .llvm r b then 1 else n },
      ["unchecked llvm refusal"]),
    ("compiler: case 13's LCB limit stop in place of a return", 45, replaced .checked .lcb stop13,
      ["checked lcb refusal"]),
    ("compiler: case 12's LCB limit stop in place of case 13's", 13, replaced .checked .lcb stop12,
      ["checked lcb refusal"]),
    ("compiler: case 10's returns past case 13's LCB limit", 13, replaced .checked .lcb returns10,
      ["checked lcb Memory", "checked lcb BIR"]),
    ("compiler: case 13's second size above its limit in place of the first", 13,
      onlyAt .checked .lcb "refusal" fun | .stopped n _ => .stopped n (limitLine .lcb second13) | o => o,
      ["checked lcb refusal"]),
    ("limit: a stop where no size is above its limit", 36,
      sizesAt .unchecked .lcb fun s => s.map fun (n, m, l) => (n, min m l, l),
      ["unchecked lcb refusal"]),
    ("limit: case 13's stop and body on a program the specification refuses", 30,
      { replaced .unchecked .lcb stop13 with sizes := (sizesAt .unchecked .lcb fun _ => sizes13).sizes },
      ["unchecked lcb refusal"]),
    ("limit: case 12's body sizes on case 13", 13,
      sizesAt .checked .lcb (fun _ => sizes12), ["generator", "checked lcb refusal"]),
    ("limit: the scanner's cutoff before case 13's LCB body (must pass)", 15,
      { sizes := fun _ _ b s => if b == .lcb then sizes13 else s }, []),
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
  let judged := cases.map fun (name, index, plant, expected) => (s!"{name} (case {index})", do
    let found := (← judgeAt index (plant.over base)).found
    let subjects := (found.map (·.subject)).mergeSort
    unless subjects == expected.mergeSort do
      fail s!"reported {found.map fun d => s!"{d.subject}: {d.detail}"}")
  -- The reporting path, through the campaign's own `examine` and `report`: each plant's failure
  -- comes back as a record whose key replays the input, made as stated. A wrong nonzero return,
  -- on a case and on a mutated case's repaired program, shrinks to the smallest return the plant
  -- still changes. On a boundary chain, which shrinks one addition at a time, a deadline already
  -- past stops shrinking before it starts. A boundary chain's predicted size, wrong under case
  -- 12's body, reproduces on the case alone. Where every smaller candidate cannot be judged (its
  -- carriers get no evaluation steps), none reproduces the discrepancy. An input the comparison
  -- cannot judge is recorded unshrunk.
  let case5 := generate ⟨20261207, 5⟩
  let some repaired := (generate ⟨20261207, 102⟩).repaired | fail "case 102 has no repaired program"
  let wrongReturn := onlyAt .checked .llvm "BIR" returnPlusOne
  let returnsOne := some (Lean.Json.mkObj [("class", Lean.toJson "exit"), ("value", Lean.toJson (1 : Nat))])
  -- (name, key, input, plant, deadline passed, how the record is made, its minimized expectation
  -- (`none`: the case itself))
  let reports : List (String × Key × Input × Plant × Bool × Shrunk × Option Lean.Json) := [
    ("a wrong return", { seed := ⟨20261207, 5⟩ }, case5, wrongReturn, false, .minimal, returnsOne),
    ("a wrong return on a repaired program", ⟨⟨20261207, 102⟩, true⟩, repaired, wrongReturn, false,
      .minimal, returnsOne),
    ("a wrong return on a boundary chain past the deadline", { seed := ⟨20261207, 12⟩ },
      generate ⟨20261207, 12⟩, wrongReturn, true, .deadline, none),
    ("case 12's body sizes on case 13", { seed := ⟨20261207, 13⟩ }, generate ⟨20261207, 13⟩,
      sizesAt .checked .lcb (fun _ => sizes12), false, .minimal, none),
    ("a wrong return whose smaller candidates cannot be judged", { seed := ⟨20261207, 5⟩ }, case5,
      { wrongReturn with steps := fun i n => if i.source.data == case5.source.data then n else 0 },
      false, .minimal, none),
    ("an input that cannot be judged", { seed := ⟨20261207, 5⟩ }, case5, { steps := fun _ _ => 0 }, false,
      .unshrunk "", none)]
  -- A report control shrinks with no deadline, or with one already past.
  let reported := reports.map fun (name, key, input, plant, late, made, minimizedExpected) =>
    (s!"report {name} ({key.text})", do
      say s!"CONTROL {name} (planted)"
      let plant := plant.over base
      let (_, some failure) ← examine key input (boundsOf key.seed) plant
        | fail "no failure"
      let (record, shrunk) ← report key input (boundsOf key.seed) plant failure (if late then some 0 else none)
      let replayed := (record.getObjValAs? String "seed").toOption.bind Key.parse |>.bind Key.input
      let minimized := match minimizedExpected with
        | some expected => record.getObjValD "minimizedExpected" == expected
        | none => record.getObjValD "minimizedSource" == record.getObjValD "source"
      unless shrunk.kind == made.kind && replayed.map (·.source.data) == some input.source.data && minimized do
        fail s!"record {record.compress}")
  return judged ++ reported

/-- Run the planted controls over `base`, every one whatever the others give: the number caught,
and a problem for each one that is not (or one for all, if their real results cannot be had). -/
private def controls (base : Plant) : IO (Nat × List String) := do
  match ← (plantedControls base).toBaseIO with
  | .error e => return (0, [s!"controls: their real results cannot be had ({e})"])
  | .ok checks =>
    let mut problems : List String := []
    for (name, check) in checks do
      try check catch e => problems := problems ++ [s!"control {name}: {e}"]
    return (checks.length - problems.length, problems)

/-- What a run of the gate found: the records `report` gave for the failing inputs, in campaign
order, each with how it was made, the campaign's coverage, and why it fails (none: it passes). -/
private structure Outcome where
  records : List (Lean.Json × Shrunk)
  coverage : Lean.NameMap Nat
  problems : List String

/-- The gate on the campaign cases `indices`, every comparison under `base` (none in the gate),
against the LCB limit stops `pins` (`expectedStops` in the gate): the planted controls, then the
campaign, then a record for every failing input, before the gate's problems are stated. A failing
control, a result the controls cannot have, an input that cannot be judged and a failure to shrink
are each collected, not raised, so every failing input gets its record whatever the controls give.
An input fails on a discrepancy, if it cannot be judged, or if the LCB limit stops the comparison
accepted on it are not the pins on its key. A pin whose key is no input of the campaign (an index
outside it, a repaired key of a case that is not mutated, a malformed key) fails the gate, and so
do pins not in campaign order. -/
private def orchestrate (base : Plant) (indices : List Nat) (pins : List (String × String × String))
    (deadline : Option Nat) : IO Outcome := do
  let (caught, controlProblems) ← controls base
  IO.println s!"Slice 0 corpus: {caught} planted controls caught"
  let campaign ← IO.monoMsNow
  let mut coverage : Lean.NameMap Nat := {}
  let mut inputs : List Key := []
  let mut stops : List (Key × LimitStop) := []
  let mut failures : List (Key × Input × Bounds × Failure) := []
  for index in indices do
    let seed : Seed := ⟨20261207, index⟩
    coverage := countCoverage coverage (generate seed)
    for (key, input) in inputsOf seed do
      inputs := inputs ++ [key]
      let (accepted, failure) ← examine key input (boundsOf seed) base
      stops := stops ++ accepted.map (key, ·)
      let observed := accepted.map fun s => (key.text, s.subject, s.predicted.1)
      let own := pins.filter (·.1 == key.text)
      let failure := failure.orElse fun _ => if observed == own then none else
        some (.unpinned s!"LCB limit stops {observed.map (·.2)}, pinned {own.map (·.2)}")
      if let some failure := failure then
        if let .unpinned why := failure then say s!"UNPINNED {key.text}: {why}"
        failures := failures ++ [(key, input, boundsOf seed, failure)]
  IO.println s!"Slice 0 corpus: {indices.length} cases, {inputs.length} inputs, against the specification \
    in {((← IO.monoMsNow) - campaign)} ms"
  IO.println s!"LCB limit stops, each at the first size of the emitted body above its limit: {stops.length}"
  for (key, s) in stops do
    let (r, m, l) := s.predicted
    IO.println s!"  {key.text} {s.subject}: predicted {r} {m} > {l}; observed {(s.line.replace "\n" "").quote}"
  IO.println s!"coverage {(coverageJson coverage).compress}"
  let mut records : List (Lean.Json × Shrunk) := []
  for (key, input, bounds, failure) in failures do
    say s!"REPLAY {key.text} ({failure.label})"
    records := records ++ [← report key input bounds base failure deadline]
  let mut problems := controlProblems
  -- The pins on the campaign's inputs were compared input by input; any other names no input of
  -- it (a malformed key is no input's text, since every key's text parses back to it).
  let gone := pins.filter fun (key, _) => !inputs.any (·.text == key)
  unless gone.isEmpty do problems := problems ++ [s!"pinned LCB limit stops on inputs the campaign lacks: {gone}"]
  let positions := pins.filterMap fun (key, _) => inputs.findIdx? (·.text == key)
  unless (positions.zip positions.tail).all fun (a, b) => a ≤ b do
    problems := problems ++ ["the pinned LCB limit stops are not in campaign order"]
  unless failures.isEmpty do
    problems := problems ++ [s!"{failures.length} inputs where the compiler and the specification differ, \
      that cannot be judged, or whose LCB limit stops are not the pinned ones: {failures.map (·.1.text)}"]
  return ⟨records, coverage, problems⟩

/-- The orchestration check: the whole gate (`orchestrate`), on cases 5 and 13 against their pins
alone (the pins of `expectedStops` on keys of those cases; the gate passes all of them), under three
regressions of the compiler or its evaluator, with shrinking past its deadline. Each run must end,
not throw, and checks two things. Its records, as `report` gave them, are for exactly the stated
keys in campaign order, and each is the record of its key's input with that input as its smallest
case (`caseRecord`, the input replayed from the key), made the stated way: stopped at the deadline
for a discrepancy, unshrunk for an input not judged or recorded for its stops. Its control problems
are as stated: one whose text starts with the given prefix, or none.
- An evaluation bound of zero steps: cases 5 and 13 have carriers to evaluate and cannot be judged,
  and neither can case 10, whose returns the controls need, so making the controls fails
  (`controls: `).
- The emitter makes case 13's checked LCB body one value larger (and the compiler prints that
  line): case 13 differs from the generator's predicted size, a boundary discrepancy, and some
  control fails (`control `).
- The emitter makes case 5's checked LCB body case 13's, and the compiler stops on it as on case 13:
  the comparison accepts the stop, which is not pinned, and case 5 is recorded for its stops; no
  control fails. -/
private def orchestrationChecks : IO (List String) := do
  let case5 := generate ⟨20261207, 5⟩
  let case13 := generate ⟨20261207, 13⟩
  let run13 ← runAt {} 13 .checked .lcb
  let some (some first13) := (boundsOf ⟨20261207, 13⟩).chain | fail "case 13 is no boundary chain above a limit"
  let grown : Size := (first13.1, first13.2.1 + 1, first13.2.2)
  let atCheckedLCB (r : Interfaces.Route) (b : Interfaces.BackendKind) : Bool := r == .checked && b == .lcb
  let unshrunk : Shrunk := .unshrunk ""
  -- (name, regression, the records' keys and how each is made, the control problems' prefix)
  let regressions : List (String × Plant × List (String × Shrunk) × Option String) := [
    ("an evaluation bound of zero steps", { steps := fun _ _ => 0 },
      [("slice0-v2:20261207:5", unshrunk), ("slice0-v2:20261207:13", unshrunk)], some "controls: "),
    ("case 13's checked LCB body one value larger",
      { sizes := fun i r b s => if i.source.data == case13.source.data && atCheckedLCB r b then
          s.map fun x => if x == first13 then grown else x else s
        compiler := fun i r b os => if i.source.data == case13.source.data && atCheckedLCB r b then os.map fun
          | (c, .stopped n line) => (c, .stopped n (if line == limitLine .lcb first13 then limitLine .lcb grown else line))
          | co => co else os },
      [("slice0-v2:20261207:13", .deadline)], some "control "),
    ("case 13's checked LCB body and limit stop on case 5",
      { sizes := fun i r b s => if i.source.data == case5.source.data && atCheckedLCB r b then run13.sizes else s
        compiler := fun i r b os => if i.source.data == case5.source.data && atCheckedLCB r b then
          run13.observed else os },
      [("slice0-v2:20261207:5", unshrunk)], none)]
  -- Only these cases run, so only their pins apply; every pin of the gate is checked by the gate.
  let indices := [5, 13]
  let pins := expectedStops.filter fun (key, _) => (Key.parse key).any (indices.contains ·.seed.index)
  let mut problems : List String := []
  for (name, base, expected, controlsFail) in regressions do
    say s!"ORCHESTRATION {name} (planted on the whole gate)"
    let outcome ← orchestrate base indices pins (some 0)
    let recordsAsStated := outcome.records.length == expected.length &&
      (outcome.records.zip expected).all fun ((record, shrunk), (text, made)) =>
        match (Key.parse text).bind fun key => (Key.input key).map (key, ·) with
        | some (key, input) => record == caseRecord key input (some input) && shrunk.kind == made.kind
        | none => false
    let controlProblems := outcome.problems.filter (·.startsWith "control")
    let controlsAsStated := match controlsFail with
      | some kind => controlProblems.any (·.startsWith kind)
      | none => controlProblems.isEmpty
    unless recordsAsStated && controlsAsStated do
      problems := problems ++ [s!"orchestration check {name}: records \
        {outcome.records.map fun (r, s) => s!"{r.compress} ({s.kind})"}, problems {outcome.problems}"]
  return problems

/-- The gate (`SLICE0_GATE_MODE` unset): the generator's self-test, then `orchestrate` on the
campaign, then its coverage. With `SLICE0_GATE_MODE=orchestration`, the orchestration check. -/
private def run : IO Unit := do
  let started ← match (← IO.getEnv "SLICE0_GATE_STARTED").bind String.toNat? with
    | some started => pure started
    | none => IO.monoMsNow
  if (← IO.getEnv "SLICE0_GATE_MODE") == some "orchestration" then
    let problems ← orchestrationChecks
    unless problems.isEmpty do fail (String.intercalate "; " problems)
    IO.println s!"Slice 0 corpus: the gate wrote every record under each regression, in \
      {(← IO.monoMsNow) - started} ms"
    return
  let selfTest ← (Slice0Fuzz.run ["self-test"]).toBaseIO
  let outcome ← orchestrate {} (List.range caseCount) expectedStops (some (started + shrinkDeadline))
  let mut problems := outcome.problems
  if let .error e := selfTest then problems := s!"generator self-test: {e}" :: problems
  let missing := requiredCoverage.filter fun tag => (outcome.coverage.find? (Lean.Name.mkSimple tag)).isNone
  unless missing.isEmpty do problems := problems ++ [s!"the campaign misses coverage {missing}"]
  unless problems.isEmpty do fail (String.intercalate "; " problems)
  IO.println "Slice 0 registered corpus agrees with the specification"

#eval run

end Slice0Fuzz.Gate
