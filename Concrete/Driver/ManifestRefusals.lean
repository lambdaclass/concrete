import Concrete.Driver.Project
import Concrete.ExceptLemmas

/-!
# Where a manifest refusal points

`decodeManifest` refuses a root manifest before a `Source` exists, so `Concrete.Driver.Refusals`
says nothing about it. `BrokenAt bytes rule span` is the specification's verdict with its location:
the manifest bytes break `rule` at `span`. It is stated over the manifest specification
(`ConcreteSpec/Spec/Manifest.lean`): the recognized document's headers and entries, with their
recorded spans, and the rules' judgments.

`decodeManifest_refused`: every refusal of `decodeManifest` cites a rule and a span at which the
bytes break that rule.

The decided record ([diagnostics table](../../docs/decisions.md#decided-2026-12-06-language-rules-pin))
fixes these spans: a missing pin at the document start; an unsupported or ill-typed pin, and a
wrong `budgets.ssa-work-ticks` or `policy.max-stack-bytes`, at the whole value; a malformed bare
value at the whole token; an unknown table or key at its header or key. Findings, where it does
not (nothing is ruled here):

* `SchemaItemKnown@4` on a dotted path. The table's row reads "Unknown table, array of tables or key
  after an accepted pin | `MANIFEST-KEY` | `SchemaItemKnown@4` (revision 3 until 2026-12-11) | Table
  or array-of-tables header, or key". Is the header of `[a.b]` its whole path, or its first segment?
  Reported: the first segment (`Header.span`, `Entry.key`), so `[a.b]` is cited at `a`. If the row
  means the whole header, that is a deviation from it.
* `SizeAccepted@1`: is it the first byte past the limit, or the document? Reported: that byte.
* `EncodingAccepted@1`: is it the byte where no scalar continues, or the whole ill-formed sequence?
  Reported: that byte.
* `SyntaxAccepted@3` and `DepthAccepted@3` other than a malformed bare value: which token is cited?
  Reported: the one the recognizer stops at.

What the theorem does not say:

* A malformed bare value is cited whole: `WholeBareValue` says over the text alone where such a value
  starts and ends, and fixes both: two that overlap are the same (`WholeBareValue.unique`). It does not
  choose between bare values apart from each other, and it holds of a bare key too. Which of them the
  recognizer takes for the malformed value, and every other `SyntaxAccepted@3` or `DepthAccepted@3` location, is the
  specification's own recognizer's word (`Manifest.parse`), which the compiler runs: no judgment
  independent of the recognizer states where a text stops being TOML.
* It states that the rule is broken at the span, not that this is the first violation.
* `MANIFEST-READ` cites no rule and no span, and is raised by the file read before `decodeManifest`.
-/

namespace Concrete.Driver.ManifestRefusals

open Concrete.Driver.Project
open Concrete.ExceptLemmas
open ConcreteSpec.Core (RuleId)
open ConcreteSpec.Project
open ConcreteSpec.Project.Manifest

/-- The manifest's bytes decode to `text` and the recognizer reads `text` as `doc`. -/
def Recognized (bytes : ByteArray) (doc : Document) : Prop :=
  ∃ text, manifestText bytes = .ok text ∧ parse depthLimit text = .ok doc

/-- The policy keys the compiler's schema admits. -/
private abbrev admitted : List PolicyKey := [.maxStackBytes]

/-- The manifest `bytes` breaks `rule` at `span`. -/
inductive BrokenAt (bytes : ByteArray) : RuleId → ByteSpan → Prop
  /-- More bytes than the limit: the first byte past it. -/
  | size : ¬ SizeAccepted bytes.size → BrokenAt bytes sizeRule ⟨byteLimit, byteLimit + 1⟩
  /-- The same limit, checked again on the decoded text. -/
  | textSize {text : String} : manifestText bytes = .ok text → ¬ SizeAccepted text.utf8ByteSize →
      BrokenAt bytes sizeRule ⟨byteLimit, byteLimit + 1⟩
  /-- Not UTF-8: the first byte where no scalar continues. -/
  | encoding {offset : Nat} : ConcreteSpec.Surface0.FirstError bytes.data.toList offset →
      BrokenAt bytes encodingRule ⟨offset, min (offset + 1) bytes.size⟩
  /-- A bare value that is no TOML value: the whole bare value (`WholeBareValue`, stated over the text
  alone), and no part of it. -/
  | badValue {text : String} {span : ByteSpan} : manifestText bytes = .ok text →
      parse depthLimit text = .error (.badValue span) → WholeBareValue text.toList span →
      BrokenAt bytes syntaxRule span
  /-- Malformed elsewhere, defined twice or too deeply nested: where the specification's recognizer
  stops. -/
  | unrecognized {text : String} {error : Error} : manifestText bytes = .ok text →
      parse depthLimit text = .error error → (∀ span, error ≠ .badValue span) →
      BrokenAt bytes (Refusal.invalid error).rule (Refusal.invalid error).span
  /-- No pin: the document start. -/
  | missingPin {doc : Document} : Recognized bytes doc →
      (∀ entry ∈ doc.entries, entry.path ≠ languageRulesVersionPath) →
      ¬ LanguagePinAccepted (supportedLanguage, .project none) → BrokenAt bytes languagePinRule ⟨0, 0⟩
  /-- A pin of another version: its whole value. -/
  | unsupportedPin {doc : Document} {entry : Entry} {version : LanguageRulesVersion} :
      Recognized bytes doc → entry ∈ doc.entries → entry.path = languageRulesVersionPath →
      languageRulesVersion? entry.value = some version →
      ¬ LanguagePinAccepted (supportedLanguage, .project (some version)) →
      BrokenAt bytes languagePinRule entry.span
  /-- A pin that is not a canonical version string: its whole value. -/
  | pinValue {doc : Document} {entry : Entry} : Recognized bytes doc → entry ∈ doc.entries →
      entry.path = languageRulesVersionPath → ¬ LanguageRulesVersionValueAccepted entry.value →
      BrokenAt bytes languageRulesVersionValueRule entry.span
  /-- An unknown table or array of tables: its header's recorded span. -/
  | unknownHeader {doc : Document} {header : Header} : Recognized bytes doc → header ∈ doc.tables →
      ¬ SchemaItemKnown (admitted, if header.array then .arrayTable header.path else .table header.path) →
      BrokenAt bytes schemaItemRule header.span
  /-- An unknown key, or an unknown table assigned inline: its key's recorded span. -/
  | unknownKey {doc : Document} {entry : Entry} : Recognized bytes doc → entry ∈ doc.entries →
      ¬ SchemaItemKnown (admitted, if entry.value = .inlineTable then .table entry.path else .key entry.path) →
      BrokenAt bytes schemaItemRule entry.key
  /-- A wrong SSA work limit: its whole value. -/
  | ssaWorkTicks {doc : Document} {entry : Entry} : Recognized bytes doc → entry ∈ doc.entries →
      entry.path = ssaWorkTicksPath → ¬ SSAWorkTicksAccepted entry.value →
      BrokenAt bytes ssaWorkTicksRule entry.span
  /-- A wrong stack budget: its whole value. -/
  | maxStackBytes {doc : Document} {entry : Entry} : Recognized bytes doc → entry ∈ doc.entries →
      admittedKey? admitted entry.path = some .maxStackBytes → ¬ MaxStackBytesAccepted entry.value →
      BrokenAt bytes maxStackBytesRule entry.span

/-- A guarded step that fails fails its guard, with the guard's error. -/
private theorem guard_error {ε β : Type _} {c : Prop} [Decidable c] {found e : ε} {s s' : β}
    (h : (if c then pure s else do throw found; pure s' : Except ε β) = .error e) :
    ¬ c ∧ e = found := by
  split at h
  · cases h
  · rename_i broken
    exact ⟨broken, (Except.error.inj h).symm⟩

/-- A loop that fails fails in the body of one of its elements. -/
private theorem forIn_error {ε α β : Type _} {f : α → β → Except ε (ForInStep β)} {e : ε} :
    ∀ {xs : List α} {init : β}, (forIn xs init f : Except ε β) = .error e →
      ∃ x ∈ xs, ∃ state, f x state = .error e
  | [], _, h => by cases h
  | x :: xs, init, h => by
    rw [List.forIn_cons] at h
    rcases bind_eq_error.mp h with failed | ⟨step, -, rest⟩
    · exact ⟨x, List.mem_cons_self, init, failed⟩
    · cases step with
      | done _ => cases rest
      | yield state =>
        obtain ⟨y, member, found⟩ := forIn_error rest
        exact ⟨y, List.mem_cons_of_mem _ member, found⟩

private theorem admitted_only {path : List String} {key : PolicyKey}
    (found : admittedKey? admitted path = some key) : key = .maxStackBytes := by
  unfold admittedKey? at found
  split at found
  · simpa using (Option.filter_eq_some_iff.mp found).2
  · cases found

/-- A refusal of the 0.1 schema is an item of the document that breaks the cited rule. -/
private theorem schema_refused {bytes : ByteArray} {doc : Document} {pin : Pin} {error : SchemaError}
    (recognized : Recognized bytes doc) (refused : schemaV0_1 pin doc = .error error) :
    BrokenAt bytes error.rule error.span := by
  unfold schemaV0_1 schemaV0_1At at refused
  rcases bind_eq_error.mp refused with header | ⟨_, -, refused⟩
  · obtain ⟨header, member, _, failed⟩ := forIn_error header
    obtain ⟨unknown, rfl⟩ := guard_error failed
    exact .unknownHeader recognized member (by simpa using unknown)
  · rcases bind_eq_error.mp refused with failed | ⟨_, -, impossible⟩
    · obtain ⟨entry, member, _, failed⟩ := forIn_error failed
      dsimp only at failed
      split at failed
      · cases failed
      split at failed
      · rename_i path
        split at failed
        · cases failed
        · rename_i wrong
          cases failed
          exact .ssaWorkTicks recognized member path (by simp [SSAWorkTicksAccepted, wrong])
      split at failed
      · rename_i path
        split at failed
        · cases failed
        · rename_i wrong
          cases failed
          exact .maxStackBytes recognized member path (by simp [MaxStackBytesAccepted, wrong])
      · rename_i key other path
        exact absurd (admitted_only path) other
      · obtain ⟨unknown, rfl⟩ := guard_error failed
        exact .unknownKey recognized member (by simpa using unknown)
    · cases impossible

/-- A document whose pin gate reads no pin has no pin key. -/
private theorem pin_absent {doc : Document} (read : pin? doc = .ok none) :
    ∀ entry ∈ doc.entries, entry.path ≠ languageRulesVersionPath := by
  unfold pin? at read
  split at read
  · rename_i none
    simpa using none
  · split at read <;> cases read

/-- The pin the gate reads is the value of a root pin key. -/
private theorem pin_found {doc : Document} {pin : Pin} (read : pin? doc = .ok (some pin)) :
    ∃ entry ∈ doc.entries, entry.path = languageRulesVersionPath ∧
      languageRulesVersion? entry.value = some pin.version ∧ entry.span = pin.span := by
  unfold pin? at read
  split at read
  · cases read
  · rename_i entry found
    split at read
    · rename_i value
      cases read
      exact ⟨entry, List.mem_of_find?_eq_some found, by simpa using List.find?_some found, value, rfl⟩
    · cases read

/-- **Manifest refusals point where the manifest breaks the rule.** -/
theorem decodeManifest_refused {bytes : ByteArray} {refusal : ManifestRefusal}
    (refused : decodeManifest bytes = .error refusal) :
    ∃ rule span, refusal.reference = some (rule, span) ∧ BrokenAt bytes rule.val span := by
  unfold decodeManifest at refused
  rcases bind_eq_error.mp refused with failed | ⟨text, read, refused⟩
  · unfold manifestText at failed
    simp only [bind, Except.bind, throw, throwThe, MonadExceptOf.throw, pure, Except.pure] at failed
    split at failed
    · rename_i large
      cases failed
      exact ⟨_, _, rfl, .size large⟩
    · split at failed
      · cases failed
      · rename_i stop
        cases failed
        exact ⟨_, _, rfl, .encoding (Lex.decode_error_first stop)⟩
  rcases bind_eq_error.mp refused with failed | ⟨doc, document, refused⟩
  · unfold manifestDocument at failed
    split at failed
    · rename_i large
      cases failed
      exact ⟨_, _, rfl, .textSize read large⟩
    · obtain ⟨error, stopped, rfl⟩ := mapError_eq_error.mp failed
      cases error with
      | badValue span => exact ⟨_, _, rfl, .badValue read stopped (parse_badValue stopped)⟩
      | _ => exact ⟨_, _, rfl, .unrecognized read stopped (by simp)⟩
  have recognized : Recognized bytes doc := by
    unfold manifestDocument at document
    split at document
    · cases document
    · exact ⟨text, read, mapError_eq_ok.mp document⟩
  rcases bind_eq_error.mp refused with failed | ⟨pin, pinned, refused⟩
  · obtain ⟨error, failed, rfl⟩ := mapError_eq_error.mp failed
    unfold pin? at failed
    split at failed
    · cases failed
    · rename_i entry found
      split at failed
      · cases failed
      · rename_i wrong
        cases failed
        exact ⟨_, _, rfl, .pinValue recognized (List.mem_of_find?_eq_some found)
          (by simpa using List.find?_some found) (by simp [LanguageRulesVersionValueAccepted, wrong])⟩
  have pinned := mapError_eq_ok.mp pinned
  dsimp only at refused
  rcases bind_eq_error.mp refused with failed | ⟨version, selected, refused⟩
  · obtain ⟨error, failed, rfl⟩ := mapError_eq_error.mp failed
    have rejected : ¬ LanguagePinAccepted (supportedLanguage, .project (pin.map Pin.version)) :=
      fun accepted => by rw [(selectLanguage_correct _ _).mpr accepted] at failed; cases failed
    cases pin with
    | none => exact ⟨_, _, rfl, .missingPin recognized (pin_absent pinned) rejected⟩
    | some pin =>
      obtain ⟨entry, member, path, value, span⟩ := pin_found pinned
      have broken := BrokenAt.unsupportedPin recognized member path value rejected
      rw [span] at broken
      exact ⟨_, _, rfl, broken⟩
  · have selected := selectLanguage_ok (mapError_eq_ok.mp selected)
    subst selected
    cases pin with
    | none => exact absurd ((selectLanguage_correct _ _).mp (mapError_eq_ok.mp ‹_›)) (by decide)
    | some pin =>
      simp only [schemaOf?_supported] at refused
      rcases bind_eq_error.mp refused with failed | ⟨_, -, impossible⟩
      · obtain ⟨error, stopped, rfl⟩ := mapError_eq_error.mp failed
        have broken := schema_refused recognized stopped
        cases error <;> exact ⟨_, _, rfl, broken⟩
      · cases impossible

end Concrete.Driver.ManifestRefusals
