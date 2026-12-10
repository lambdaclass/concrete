import ConcreteChecks.Certificate.Manifest

/-!
# Certificate controls: ManifestRefusals

Controls of `Concrete.Certificate`: project manifests that `manifestSelection` refuses, so that none
of them binds a certificate. Each is decided by `cbv`. The refusals and source ranges
`Driver.Project.decodeManifest` reports are in `ManifestDecode`.

Moved from `Concrete.Certificate` (2026-12-10) so that the production module elaborates without
its controls. Statements and proofs are unchanged; the helpers another module of
`ConcreteChecks.Certificate` uses are no longer `private`.
-/

namespace ConcreteChecks.Certificate

open Concrete Concrete.Certificate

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

/-- A manifest pinning 0.2 with a table only a later version could define is refused, by the pin
gate, before its tables are read. -/
example : manifestSelection (some "language-rules-version = \"0.2\"\n[policy]\nx = 1\n".toUTF8) = none := by
  cbv

end ConcreteChecks.Certificate
