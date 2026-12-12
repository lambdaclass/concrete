import ConcreteChecks.Certificate.Manifest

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

end ConcreteChecks.Certificate
