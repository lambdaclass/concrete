import Concrete.Certificate

/-!
# Certificate controls: ManifestDecode

Controls of `Concrete.Certificate`'s manifest resolver: the refusal and source range
`Driver.Project.decodeManifest` reports for a 0.2 pin beside a float, a date-time, an array of
tables or an unknown `[policy]` key (the pin gate), and under the 0.1 pin for a float or a local
date assigned to `budgets.ssa-work-ticks` and an array of tables at the budgets path. Each is
decided by `cbv`.

Moved from `Concrete.Certificate` (2026-12-10) so that the production module elaborates without
its controls. Statements and proofs are unchanged.
-/

namespace ConcreteChecks.Certificate

open Concrete

/-! The bounded parse reads the whole TOML 1.0.0 grammar before the pin gate (ISS-0162 closed): a
0.2 pin beside a float, a date-time or an array of tables is refused at the pin gate, for its pin,
and under the 0.1 pin a float or a date-time assigned to `budgets.ssa-work-ticks` is a value
refusal at its whole value and an array of tables at the budgets path an unknown item. -/
open Driver.Project (decodeManifest) in
example : (match decodeManifest
    "language-rules-version = \"0.2\"\n[policy]\nx = 1.5\n".toUTF8 with
    | .error (.languagePin (.unsupported ⟨0, 2⟩ ⟨0, 1⟩) ⟨25, 30⟩) => true
    | _ => false) = true := by cbv
open Driver.Project (decodeManifest) in
example : (match decodeManifest
    "language-rules-version = \"0.2\"\nx = 1979-05-27T07:32:00Z\n".toUTF8 with
    | .error (.languagePin (.unsupported ⟨0, 2⟩ ⟨0, 1⟩) ⟨25, 30⟩) => true
    | _ => false) = true := by cbv
open Driver.Project (decodeManifest) in
example : (match decodeManifest
    "language-rules-version = \"0.2\"\n[[workspace.members]]\nname = 'a'\n".toUTF8 with
    | .error (.languagePin (.unsupported ⟨0, 2⟩ ⟨0, 1⟩) ⟨25, 30⟩) => true
    | _ => false) = true := by cbv
open Driver.Project (decodeManifest) in
example : (match decodeManifest
    "language-rules-version = \"0.1\"\nbudgets.ssa-work-ticks = 1.5\n".toUTF8 with
    | .error (.schema (.ssaWorkTicks .float ⟨56, 59⟩)) => true
    | _ => false) = true := by cbv
open Driver.Project (decodeManifest) in
example : (match decodeManifest
    "language-rules-version = \"0.1\"\nbudgets.ssa-work-ticks = 1979-05-27\n".toUTF8 with
    | .error (.schema (.ssaWorkTicks .localDate ⟨56, 66⟩)) => true
    | _ => false) = true := by cbv
open Driver.Project (decodeManifest) in
example : (match decodeManifest
    "language-rules-version = \"0.2\"\n[policy]\nno-alloc = true\n".toUTF8 with
    | .error (.languagePin (.unsupported ⟨0, 2⟩ ⟨0, 1⟩) ⟨25, 30⟩) => true
    | _ => false) = true := by cbv
open Driver.Project (decodeManifest) in
example : (match decodeManifest "language-rules-version = \"0.1\"\n[[budgets]]\n".toUTF8 with
    | .error (.schema (.unknown (.arrayTable ["budgets"]) ⟨33, 40⟩)) => true
    | _ => false) = true := by cbv

end ConcreteChecks.Certificate
