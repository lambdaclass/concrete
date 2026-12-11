import ConcreteSpec.CoreEquations
import ConcreteSpec.Conformance.Slice1
import ConcreteChecks.Conformance.ManifestWaiver

/-! Slice 1's manifest mutation controls (R-0499), checked by the kernel.

Each manifest mutant of the suite (`ConcreteSpec.Conformance.Slice1.cases`, a case with a base and
a manifest) is refused by the slice 1 decoder (`Conformance.decodeManifest`, the composition
`Manifest.decodeWith Manifest.schemaV0_1Slice1`), and waiving exactly the guard occurrence and
failed condition its refusal reports gives a manifest the decoder accepts
(`ManifestWaiver.isolated`, through the instrumented decoder that `ManifestWaiver.decodeW_none`
proves equal to the decoder when nothing is waived). The decoder's parser recurses on
well-founded measures, which `decide` does not unfold, so the checks evaluate by `cbv`, rewriting
with the definitions' equation lemmas into a kernel-checked proof. That the refusal is the case's
expected one is `Case.holds`, which the runner checks (`scripts/checks/compiler/slice1_driver.lean`).

The two pin refusals have no base: the pin selects the whole schema, and the schema reads the
document's pin, so a manifest without an acceptable pin fails a second reading of the pin with
either pin guard waived (`missing_pin_not_isolated`, `noncanonical_pin_not_isolated`). -/

namespace ConcreteChecks.Conformance.Slice1ManifestMutations

open ConcreteSpec.Conformance
open ConcreteSpec.Project ConcreteSpec.Project.Manifest
open ManifestWaiver (isolated decodeW)

/-- The suite's slice 1 schema is the 0.1 schema at the stage that admits every policy key. -/
theorem decodeManifest_eq (text : String) :
    decodeManifest text = decodeWith (schemaV0_1At PolicyKey.all) text := rfl

/-- The suite's manifest mutants. -/
def manifestMutants : List String :=
  ["assumptions-reserved", "policy-alias", "policy-clause-not-boolean", "stack-budget-zero"]

/-- They are every case of the suite with a base and a manifest. -/
theorem every_manifest_mutant_listed :
    (Slice1.cases.filter fun c => c.base.isSome && c.manifest.isSome).map (·.id) =
      manifestMutants := by
  decide

/-- Every manifest mutant's refusal is isolated at slice 1's stage. -/
theorem manifest_mutants_isolated :
    (Slice1.cases.filter fun c => c.base.isSome && c.manifest.isSome).all
      (fun c => isolated PolicyKey.all (c.manifest.getD "")) = true := by
  cbv

/-- The suite case with this id. -/
private def manifestOf (id : String) : String :=
  ((Slice1.cases.find? (·.id == id)).bind (·.manifest)).getD ""

/-- A manifest whose refusal is the missing pin, and the same refusal, from the decoder's second
reading of the pin, with the pin gate's refusal waived. -/
private def missingPinPersists (text : String) : Bool :=
  match decodeWith (schemaV0_1At PolicyKey.all) text with
  | .error refusal =>
    !isolated PolicyKey.all text &&
      decodeW (some refusal) PolicyKey.all text == .error (.pin .missing ⟨0, 0⟩)
  | .ok _ => false

/-- An empty manifest: waiving the pin gate leaves no pin for the schema. -/
theorem missing_pin_not_isolated :
    decodeManifest (manifestOf "missing-pin") = .error (.pin .missing ⟨0, 0⟩) ∧
      missingPinPersists (manifestOf "missing-pin") = true := by
  constructor <;> cbv

/-- A noncanonical pin: waiving its value rule leaves the document without a pin. -/
theorem noncanonical_pin_not_isolated :
    (match decodeManifest (manifestOf "noncanonical-pin") with
     | .error (.schema (.languageRulesVersion ..)) => true
     | _ => false) = true ∧
      missingPinPersists (manifestOf "noncanonical-pin") = true := by
  constructor <;> cbv

end ConcreteChecks.Conformance.Slice1ManifestMutations
