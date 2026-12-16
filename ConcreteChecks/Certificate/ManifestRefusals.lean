import ConcreteChecks.Certificate.Manifest
import Concrete.Driver.ManifestRefusals

/-!
# Certificate controls: ManifestRefusals

Controls of `Concrete.Certificate`: project manifests that `manifestSelection` refuses, so that none
of them binds a certificate. Each is decided by `cbv`. The refusals and source ranges
`Driver.Project.decodeManifest` reports are in `ManifestDecode`.

Moved from `Concrete.Certificate` (2026-12-10) so that the production module elaborates without
its controls. Statements and proofs are unchanged; the helpers another module of
`ConcreteChecks.Certificate` uses are no longer `private`. The 0.2-pin control at the end also
states, as main's #338 did, that its refusal is the pin gate's and that the 0.1 pin refuses the
same text in the schema (here an unknown `[policy]` key, since `[policy]` is a 0.1 table).
-/

namespace ConcreteChecks.Certificate

open Concrete Concrete.Certificate Concrete.Certificate.Controls

/-! The resolver refuses an empty manifest (no pin), a malformed or wrongly typed pin, a reserved
table (`[assumptions]`, `[tool]`, `[dependencies]`, `workspace`), an unknown `[policy]` key
(`no-alloc`, alias `max_stack_bytes`), a zero `[policy] max-stack-bytes`, an array of tables
(`[[policy]]`), a zero SSA work limit, and an integer outside the TOML grammar. Each is evaluated
on its own. -/

private def inlineDependencies : Option ByteArray := pinned r#"dependencies = {}
"#
private def inlineZero : Option ByteArray := pinned r#"budgets = { ssa-work-ticks = 0 }
"#

example : manifestSelection (some "".toUTF8) = none := by cbv
example : manifestSelection (some "language-rules-version = \"0.01\"\n".toUTF8) = none := by cbv
example : manifestSelection (some "language-rules-version = 1\n".toUTF8) = none := by cbv
example : manifestSelection (pinned "[assumptions]\n") = none := by cbv
example : manifestSelection (pinned "[policy]\nno-alloc = true\n") = none := by cbv
example : manifestSelection (pinned "[policy]\nmax_stack_bytes = 4096\n") = none := by cbv
example : manifestSelection (pinned "[[policy]]\n") = none := by cbv
example : manifestSelection (pinned "[policy]\nmax-stack-bytes = 0\n") = none := by cbv
example : manifestSelection (pinned "[tool]\n") = none := by cbv
example : manifestSelection inlineDependencies = none := by cbv
example : manifestSelection (pinned "workspace.members = []\n") = none := by cbv
example : manifestSelection inlineZero = none := by cbv
example : manifestSelection (pinned "budgets.ssa-work-ticks = 1__0\n") = none := by cbv
example : manifestSelection (pinned "budgets.ssa-work-ticks = 01\n") = none := by cbv

open Driver.Project (decodeManifest) in
/-- A manifest pinning 0.2 with a `[policy]` key only a later version could define is refused, and
the refusal is the pin gate's, for its pin: under the 0.1 pin the same text is refused by the
schema, as the unknown key `policy.x`, so the 0.2 manifest's refusal comes from the pin gate, before
schema validation. (The bounded TOML parse reads the table syntax before the pin gate in both
cases.) -/
example : manifestSelection (some "language-rules-version = \"0.2\"\n[policy]\nx = 1\n".toUTF8) = none ∧
    (match decodeManifest "language-rules-version = \"0.2\"\n[policy]\nx = 1\n".toUTF8 with
      | .error (.languagePin (.unsupported ⟨0, 2⟩ ⟨0, 1⟩) ⟨25, 30⟩) => true
      | _ => false) = true ∧
    (match decodeManifest "language-rules-version = \"0.1\"\n[policy]\nx = 1\n".toUTF8 with
      | .error (.schema (.unknown (.key ["policy", "x"]) ⟨40, 41⟩)) => true
      | _ => false) = true :=
  ⟨by cbv, by cbv, by cbv⟩

/-! ## Malformed bare values are cited whole

The production decoder's span for a malformed bare value, at both ends. No other span that overlaps it
is a `WholeBareValue` of the same text, so the judgment `BrokenAt.badValue` states refuses it. -/

open Driver.Project (decodeManifest) in
open ConcreteSpec.Project.Manifest (WholeBareValue) in
example :
    decodeManifest "x = 1__0\n".toUTF8 = .error (.invalid (.badValue ⟨4, 8⟩)) ∧
    decodeManifest "x = 01\n".toUTF8 = .error (.invalid (.badValue ⟨4, 6⟩)) ∧
    decodeManifest "x = 1.5.5 # c\n".toUTF8 = .error (.invalid (.badValue ⟨4, 9⟩)) ∧
    decodeManifest "x = [1, 2023-02-29]\n".toUTF8 = .error (.invalid (.badValue ⟨8, 18⟩)) ∧
    decodeManifest "x = 1979-05-27 07:32:60Z\n".toUTF8 = .error (.invalid (.badValue ⟨4, 24⟩)) := by
  refine ⟨?_, ?_, ?_, ?_, ?_⟩ <;> cbv

open ConcreteSpec.Project.Manifest in
/-- No other end than the decoder's is a whole bare value that starts at the same byte. -/
example (stop : Nat) (nonempty : 4 < stop) : WholeBareValue "x = 1__0\n".toList ⟨4, stop⟩ → stop = 8 := fun whole =>
  congrArg ByteSpan.stop (whole.unique (b := ⟨4, 8⟩) (parse_badValue (limit := depthLimit) (by cbv))
    (show 4 < 8 by decide) nonempty)

open Driver.Project (decodeManifest) in
open ConcreteSpec.Project.Manifest in
/-- No later start is a whole bare value either, after a `.` (`z` of `1.z`) or after the space between a
date and a time (`07:32:60Z`). The decoder reports the whole value. -/
example :
    (decodeManifest "x = 1.z\n".toUTF8 = .error (.invalid (.badValue ⟨4, 7⟩)) ∧
      ¬ WholeBareValue "x = 1.z\n".toList ⟨6, 7⟩) ∧
    (decodeManifest "x = 1979-05-27 07:32:60Z\n".toUTF8 = .error (.invalid (.badValue ⟨4, 24⟩)) ∧
      ¬ WholeBareValue "x = 1979-05-27 07:32:60Z\n".toList ⟨15, 24⟩) := by
  refine ⟨⟨by cbv, fun part => ?_⟩, ⟨by cbv, fun part => ?_⟩⟩
  · have := part.unique (parse_badValue (limit := depthLimit) (span := ⟨4, 7⟩) (by cbv)) (by decide) (by decide)
    cases this
  · have := part.unique (parse_badValue (limit := depthLimit) (span := ⟨4, 24⟩) (by cbv)) (by decide) (by decide)
    cases this

open ConcreteSpec.Project.Manifest in
/-- The left boundary alone refuses `z` in `x = 1.z`: the suffix meets every other clause of
`WholeBareValue`, and no atom character precedes it. -/
example : ∃ before value after, "x = 1.z\n".toList = before ++ value ++ after ∧
    (⟨6, 7⟩ : ByteSpan) =
      ⟨(String.ofList before).utf8ByteSize, (String.ofList (before ++ value)).utf8ByteSize⟩ ∧
    (∀ c ∈ before.getLast?, atomChar c = false) ∧ (∃ c ∈ value.head?, atomChar c = true) ∧
    (∀ read rest, value = read ++ rest → read ≠ [] → rest ≠ [] → continues read (rest ++ after) = true) ∧
    continues value after = false ∧ scalar? (String.ofList value) = none := by
  refine ⟨"x = 1.".toList, ['z'], ['\n'], by decide, by decide, by decide, ⟨'z', rfl, by decide⟩, ?_, by decide,
    by cbv⟩
  intro read rest split left right
  have := congrArg List.length split
  have := List.length_pos_iff.mpr left
  have := List.length_pos_iff.mpr right
  simp at *
  omega

end ConcreteChecks.Certificate
