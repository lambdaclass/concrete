import ConcreteSpec.CoreEquations
import ConcreteSpec.Conformance.Slice1
import ConcreteChecks.Conformance.ManifestWaiver

/-! Slice 1's manifest mutation controls (R-0499), checked by the kernel.

Each manifest mutant of the suite (`ConcreteSpec.Conformance.Slice1.cases`, a case with a base and
a manifest) is refused by the slice 1 decoder (`Conformance.decodeManifest`, the composition
`Manifest.decodeWith Manifest.schemaV0_1Slice1`), and waiving exactly the guard occurrence and
failed condition its refusal reports gives a manifest the decoder accepts
(`ManifestWaiver.isolated`, through the instrumented decoder that `ManifestWaiver.decodeW_none`
proves is the decoder, its refusals tagged, when nothing is waived). The decoder's parser recurses on
well-founded measures, which `decide` does not unfold, so the checks evaluate by `cbv`, rewriting
with the definitions' equation lemmas into a kernel-checked proof. That the refusal is the case's
expected one is `Case.holds`, which the runner checks (`scripts/checks/compiler/slice1_driver.lean`).

The suite's pin refusals have no base. On each of its three pin fixtures the kernel checks the
instrumented decoder's result with exactly the reported refusal waived: waiving the pin gate on
`missing-pin` and `unsupported-pin-with-policy` selects no version, so there is no schema to read
the manifest with (`ManifestWaiver.Stop.unselected`, which the instrumented decoder gives only
under a waived pin refusal, `ManifestWaiver.decodeW_unselected`); waiving the value rule on
`noncanonical-pin` leaves a document without a pin, which the pin gate refuses. These are checks
of these fixtures, not of every manifest. -/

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

/-- The manifest of the suite case with this id, or which lookup failed: no case has the id, or
its case has no manifest. -/
private def manifestOf (id : String) : Except String String :=
  match Slice1.cases.find? (·.id == id) with
  | none => .error "no suite case has this id"
  | some c =>
    match c.manifest with
    | none => .error "the case has no manifest"
    | some text => .ok text

/-- The decoder's refusal of the manifest of the suite case with this id, and the instrumented
decoder's result with exactly that refusal waived; an error when there is no such manifest or the
decoder accepts it. -/
private def waivedOnce (id : String) :
    Except String (Refusal × Except ManifestWaiver.Stop Settings) := do
  let text ← manifestOf id
  match decodeWith (schemaV0_1At PolicyKey.all) text with
  | .error refusal => pure (refusal, decodeW (some refusal) PolicyKey.all text)
  | .ok _ => throw "the decoder accepts the manifest"

/-- The checks below read their fixture from the suite: a key naming no case, a case without a
manifest, or a manifest the decoder accepts gives no result for them to match. -/
theorem waivedOnce_requires_fixture :
    [("no-such-case", "no suite case has this id"), ("overflow", "the case has no manifest"),
     ("pinned", "the decoder accepts the manifest")].all
      (fun (id, why) => match waivedOnce id with
        | .error e => e == why
        | .ok _ => false) = true := by
  cbv

/-- An empty manifest is refused by the pin gate as missing its pin, at the document; waived, the
gate selects no version, so the decoder has no schema and `isolated` is false. -/
theorem missing_pin_not_isolated :
    (match waivedOnce "missing-pin" with
     | .ok (.pin .missing ⟨0, 0⟩, .error .unselected) => true
     | _ => false) = true := by
  cbv

/-- A pin other than the supported version is refused by the pin gate; waived, the gate selects no
version, so the decoder has no schema and `isolated` is false. -/
theorem unsupported_pin_not_isolated :
    (match waivedOnce "unsupported-pin-with-policy" with
     | .ok (.pin (.unsupported ..) _, .error .unselected) => true
     | _ => false) = true := by
  cbv

/-- A noncanonical pin is refused by the pin value rule; waived, the document has no pin, which
the (unwaived) pin gate refuses at the document, so `isolated` is false. -/
theorem noncanonical_pin_not_isolated :
    (match waivedOnce "noncanonical-pin" with
     | .ok (.schema (.languageRulesVersion ..), .error (.refused (.pin .missing ⟨0, 0⟩))) => true
     | _ => false) = true := by
  cbv

end ConcreteChecks.Conformance.Slice1ManifestMutations
