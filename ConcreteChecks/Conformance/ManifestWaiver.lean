import ConcreteSpec.Spec.Manifest

/-! The manifest decoder with one guard occurrence waived, for the manifest mutation controls
(R-0499).

A manifest mutant isolates its obligation when waiving the one guard occurrence its refusal
reports, with that guard's ordinary effect, leaves a manifest the decoder accepts. `decodeW` is
`Manifest.decodeWith` at a stage's schema (`Manifest.schemaV0_1At`) instrumented with a waiver: the
refusal a guard occurrence would throw, which names the guard's rule, the item or value it judges
and its span, so it identifies exactly one occurrence and one failed condition. `decodeW_none`
proves that with nothing waived it is that decoder, on every text.

The effect of a waived occurrence:
* a schema guard (`SchemaItemKnown`, `SSAWorkTicksAccepted`, `PolicyClauseValueAccepted`,
  `MaxStackBytesAccepted`): the header or entry it judges contributes nothing, as an item the schema
  knows and a value it ignores;
* the pin value rule (`LanguageRulesVersionValueAccepted`): the document has no pin;
* the pin gate (`LanguagePinAccepted`): no version is selected, and the schema reads the
  document's own pin. The schema needs a pin, so a document without one is still refused, at the
  decoder's second reading of the pin (`let some accepted := pin`).

The size and syntax guards have no waivable effect: a text they refuse has no document. -/

namespace ConcreteChecks.Conformance.ManifestWaiver

open ConcreteSpec.Project
open ConcreteSpec.Project.Manifest

/-- Whether the waiver names exactly this refusal. -/
def waives : Option Refusal → Refusal → Bool
  | none, _ => false
  | some w, r => w == r

/-- A guarded step: its refusal, if waived, is replaced by `fallback`. -/
def waivable {α : Type} (w : Option Refusal) (step : Except Refusal α) (fallback : α) :
    Except Refusal α :=
  match step with
  | .error r => if waives w r then .ok fallback else .error r
  | .ok a => .ok a

/-- `schemaV0_1At` with the schema refusal the waiver names lifted. -/
def schemaW (w : Option Refusal) (admitted : List PolicyKey) : Schema := fun pin doc => do
  for header in doc.tables do
    let item := if header.array then Item.arrayTable header.path else .table header.path
    unless decide (SchemaItemKnown (admitted, item)) ||
        waives w (.schema (.unknown item header.span)) do
      throw (.unknown item header.span)
  let mut ticks := none
  let mut stack := none
  let mut required : List PolicyKey := []
  for entry in doc.entries do
    if entry.path = languageRulesVersionPath then continue
    else if entry.path = ssaWorkTicksPath then
      match ssaWorkTicks? entry.value with
      | some n => ticks := some n
      | none =>
        unless waives w (.schema (.ssaWorkTicks entry.value entry.span)) do
          throw (.ssaWorkTicks entry.value entry.span)
    else
      match admittedKey? admitted entry.path with
      | some .maxStackBytes =>
        match maxStackBytes? entry.value with
        | some n => stack := some n
        | none =>
          unless waives w (.schema (.maxStackBytes entry.value entry.span)) do
            throw (.maxStackBytes entry.value entry.span)
      | some key =>
        match clauseValue? entry.value with
        | some true => required := key :: required
        | some false => pure ()
        | none =>
          unless waives w (.schema (.clauseValue key entry.value entry.span)) do
            throw (.clauseValue key entry.value entry.span)
      | none =>
        let item := if entry.value = .inlineTable then Item.table entry.path else .key entry.path
        unless decide (SchemaItemKnown (admitted, item)) ||
            waives w (.schema (.unknown item entry.key)) do
          throw (.unknown item entry.key)
  return ⟨some pin, ticks, stack,
    PolicyKey.all.filterMap fun key => if key ∈ required then key.clause? else none⟩

/-- `decodeWith (schemaV0_1At admitted)` with the refusal the waiver names lifted. -/
def decodeW (w : Option Refusal) (admitted : List PolicyKey) (text : String) :
    Except Refusal Settings := do
  unless decide (SizeAccepted text.utf8ByteSize) do throw .size
  let doc ← (parse depthLimit text).mapError .invalid
  let pin ← waivable w ((pin? doc).mapError .schema) none
  let span := (pin.map Pin.span).getD ⟨0, 0⟩
  let _ ← waivable w
    ((selectLanguage supportedLanguage (.project (pin.map Pin.version))).mapError (.pin · span))
    supportedLanguage
  let some accepted := pin | throw (.pin .missing span)
  (schemaW w admitted accepted doc).mapError .schema

/-! ### With nothing waived, the instrumented decoder is the decoder -/

private theorem waives_none (r : Refusal) : waives none r = false := rfl

private theorem waivable_none {α : Type} (step : Except Refusal α) (fallback : α) :
    waivable none step fallback = step := by
  cases step <;> rfl

private theorem throw_bind {β : Type} (e : SchemaError) (f : Unit → Except SchemaError β) :
    (throw e >>= f) = throw e := rfl

theorem schemaW_none (admitted : List PolicyKey) :
    schemaW none admitted = schemaV0_1At admitted := by
  funext pin doc
  simp only [schemaW, schemaV0_1At, waives_none, Bool.or_false, Bool.false_eq_true, ↓reduceIte,
    throw_bind]; rfl

/-- With nothing waived, the instrumented decoder is `decodeWith` at the stage's schema, on every
text. -/
theorem decodeW_none (admitted : List PolicyKey) (text : String) :
    decodeW none admitted text = decodeWith (schemaV0_1At admitted) text := by
  simp only [decodeW, decodeWith, waivable_none, schemaW_none]; rfl

/-! ### Isolation -/

/-- A manifest's refusal is isolated at the stage that admits `admitted`: the decoder refuses it,
and waiving exactly the guard occurrence and failed condition that refusal reports gives a
manifest the decoder accepts. -/
def isolated (admitted : List PolicyKey) (text : String) : Bool :=
  match decodeWith (schemaV0_1At admitted) text with
  | .error refusal => (decodeW (some refusal) admitted text).toBool
  | .ok _ => false

end ConcreteChecks.Conformance.ManifestWaiver

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- this module realizes the equation lemmas of its definitions, once, so every importer shares one realization.
-- One line per lemma family that any module uses; `eq_1` realizes every `eq_<n>`.
#guard_msgs (drop info) in #print axioms ConcreteChecks.Conformance.ManifestWaiver.isolated.eq_1
#guard_msgs (drop info) in #print axioms ConcreteChecks.Conformance.ManifestWaiver.waivable.eq_1
#guard_msgs (drop info) in #print axioms ConcreteChecks.Conformance.ManifestWaiver.waives.eq_1
