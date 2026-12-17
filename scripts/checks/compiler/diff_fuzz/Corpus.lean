import Slice0
import Concrete.Stages
import Concrete.Driver.Registry
import Concrete.Memory.Evaluate

/-! Corpus checks on the registered compiler. The source predictions are used to
qualify the generated controls. The installed differential campaign is separate. -/
namespace Slice0Fuzz.Gate

open Concrete
set_option autoImplicit false

private inductive Observation where
  | exit (value : Nat)
  | resource (name : String) (measured limit : Nat)
  | scannerLimit (limit : Nat)
  | outOfRange
  | unsupported
  | syntax
  deriving BEq, Repr

private def observe (backend : Interfaces.BackendKind) (route : Interfaces.Route)
    (src : ConcreteSpec.StageInterface.Source) : Except String Observation := do
  let profile := Driver.productionProfile backend .x86_64Linux Driver.productionSSAWork Driver.productionImageStackBytes
  match Driver.carriers (Driver.production profile) route src with
  | .ok carriers =>
    match Memory.Evaluate.evaluate carriers.memory 100000 with
    | .ok (.returned status stderr) =>
      if stderr.isEmpty then return .exit status.toNat
      throw "unexpected Memory stderr"
    | .ok _ => throw "expected Memory return"
    | .error failure => throw s!"Memory refused: {repr failure}"
  | .error failure =>
    match failure.toRefusal backend with
    | .backendResource "LCB" name measured limit => return .resource name measured limit
    | .source (.lexical (.digitLimit limit) _) => return .scannerLimit limit
    | .source (.core .slice0 _ _ (.atPosition _ (.operand 0) (.literalOutOfRange .u8 _))) => return .outOfRange
    | .source (.parser .outsideProduction _) => return .unsupported
    | .source (.parser .unexpectedToken _) => return .syntax
    | other => throw s!"{other.code}: {other.message}"

private def exitPrediction (input : Input) : IO Observation :=
  match input.expected with
  | .exit value => pure (.exit value.toNat)
  | _ => throw (IO.userError "control requires a predicted return")

-- A planted expectation must differ on a completed observation. Infrastructure
-- errors and unexpected refusal kinds fail before any negative control is judged.
private def check (name : String) (input : Input)
    (lcb llvm : Observation) (wrongLCB : Option Observation := none)
    (routes : List Interfaces.Route := [.checked, .unchecked]) : IO Unit := do
  let src ← match Stages.Input.load "src/main.con" input.source with
    | .ok source => pure source.stageSource
    | .error failure => throw (IO.userError failure.message)
  for route in routes do
    for (backend, expected) in [(Interfaces.BackendKind.lcb, lcb), (.llvm, llvm)] do
      let label := s!"{name} {repr route} {repr backend}"
      let actual ← match observe backend route src with
        | .ok observation => pure observation
        | .error failure => throw (IO.userError s!"{label}: {failure}")
      unless actual == expected do
        throw (IO.userError s!"{label}: expected {repr expected}, observed {repr actual}")
      if backend = .lcb then
        if let some wrong := wrongLCB then
          if actual == wrong then
            throw (IO.userError s!"{label}: accepted planted expectation {repr wrong}")

private def seeded (index : Nat) : Seed := ⟨20261207, index⟩

private def run : IO Unit := do
  Slice0Fuzz.run ["self-test"]
  let boundaries : List (Nat × Option Observation) :=
    [(10, none), (11, some (.resource "definitions" 484 480)),
      (12, some (.resource "definitions" 488 480)), (13, some (.resource "values" 492 488))]
  for (index, resource) in boundaries do
    let seed := seeded index
    let input := generate seed
    let expected ← exitPrediction input
    let wrong := if index == 12 then some (.resource "values" 488 480) else none
    check seed.text input (resource.getD expected) expected wrong [.checked]

  let atLimit := seeded 14
  let overLimit := seeded 15
  check atLimit.text (generate atLimit) .outOfRange .outOfRange
    (some (.scannerLimit 1024))
  check overLimit.text (generate overLimit) (.scannerLimit 1024)
    (.scannerLimit 1024) (some .outOfRange)

  let atomic := seeded 45
  let atomicInput := generate atomic
  let expected ← exitPrediction atomicInput
  check atomic.text atomicInput expected expected (some (.exit 1))

  for (index, mutation, refusal) in
      [(37, Mutation.multiply, Observation.unsupported), (102, .missingSemicolon, .syntax)] do
    let seed := seeded index
    let input := generate seed
    let .mutated actual program layout := input
      | throw (IO.userError s!"{seed.text}: expected a seeded mutation")
    unless actual == mutation do
      throw (IO.userError s!"{seed.text}: wrong seeded mutation")
    check seed.text input refusal refusal
    let repaired := Input.typed program layout
    let expected ← exitPrediction repaired
    check s!"{seed.text} repaired" repaired expected expected (some refusal)
  IO.println "Slice 0 registered corpus controls passed"

#eval run

end Slice0Fuzz.Gate
