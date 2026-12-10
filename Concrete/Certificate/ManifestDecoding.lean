import Concrete.Certificate

/-!
# Certificate controls: manifest decoding

The manifest-decoding examples of `Concrete/Certificate.lean`'s `Sanity` section (each evaluates the
resolver with `cbv`, the digest with `decide +kernel`). Nothing else uses them, so they build here,
in parallel with the rest of the certificate controls. The manifest fixtures they share with the
replay controls (`pinned`, `recorded`, `projectMatches_of`) stay in `Concrete.Certificate`. This
module belongs to the `Concrete` library and only its root imports it, so the library's axiom
inventory (`scripts/proofs/axioms.sh`) and the trust gate's source and example scans
(`scripts/proofs/trust_ban.sh`) cover it as they covered these examples in `Concrete.Certificate`.
-/

namespace Concrete.Certificate

open ImageTheorem ImageTheorem.Sanity

/-- Pinned manifests whose rest is an inline table (raw strings: the source scanner reads a brace in
an ordinary string as an interpolation). -/
private def inlineRaised : Option ByteArray := pinned r#"budgets = {ssa-work-ticks=64000001}
"#
private def inlineEmpty : Option ByteArray := pinned r#"budgets = {}
"#
private def inlineDependencies : Option ByteArray := pinned r#"dependencies = {}
"#
private def inlineZero : Option ByteArray := pinned r#"budgets = { ssa-work-ticks = 0 }
"#

/-- The raised limit written through a dotted key and as an inline table: TOML 1.0.0 defines the
same table, so both select the raised limit, as the header form does, and differ from it only in
the manifest identity. -/
example : ProjectMatches (pinned "budgets.ssa-work-ticks = 64000001\n")
    (recorded (pinned "budgets.ssa-work-ticks = 64000001\n")) ConcreteSpec.Project.supportedLanguage
    (Driver.productionSSAWork + 1) :=
  projectMatches_of (ticks := some (Driver.productionSSAWork + 1)) (by cbv) (by decide +kernel)
example : ProjectMatches inlineRaised
    (recorded inlineRaised) ConcreteSpec.Project.supportedLanguage
    (Driver.productionSSAWork + 1) :=
  projectMatches_of (ticks := some (Driver.productionSSAWork + 1)) (by cbv) (by decide +kernel)

/-! A pin alone, an omitted key, an empty `[budgets]` table, written as a header or as an inline table,
and the explicit default in each TOML integer form (decimal, with underscores, hexadecimal) give
single-file mode's version and limit
(`projectMatches_standalone`), so they select identical profiles; every TOML string form of the pin
decodes to the same version. They differ from single-file mode only in the manifest identity they
bind. The resolver refuses an empty manifest (no pin), a malformed or wrongly typed pin, an unknown
table and an integer outside the TOML grammar, so none of them binds a certificate. Each is
evaluated on its own. -/

example : ProjectMatches (pinned "") (recorded (pinned "")) ConcreteSpec.Project.supportedLanguage
    Driver.productionSSAWork := projectMatches_of (ticks := none) (by cbv) (by decide +kernel)
example : ProjectMatches (pinned "[budgets]\n") (recorded (pinned "[budgets]\n"))
    ConcreteSpec.Project.supportedLanguage Driver.productionSSAWork :=
  projectMatches_of (ticks := none) (by cbv) (by decide +kernel)
example : ProjectMatches (pinned "budgets.ssa-work-ticks = 64000000\n")
    (recorded (pinned "budgets.ssa-work-ticks = 64000000\n")) ConcreteSpec.Project.supportedLanguage
    Driver.productionSSAWork := projectMatches_of (ticks := some 64000000) (by cbv) (by decide +kernel)
example : ProjectMatches (pinned "budgets.ssa-work-ticks = 64_000_000\n")
    (recorded (pinned "budgets.ssa-work-ticks = 64_000_000\n")) ConcreteSpec.Project.supportedLanguage
    Driver.productionSSAWork := projectMatches_of (ticks := some 64000000) (by cbv) (by decide +kernel)
example : ProjectMatches (pinned "budgets.ssa-work-ticks = 0x3D09000\n")
    (recorded (pinned "budgets.ssa-work-ticks = 0x3D09000\n")) ConcreteSpec.Project.supportedLanguage
    Driver.productionSSAWork := projectMatches_of (ticks := some 64000000) (by cbv) (by decide +kernel)
example : ProjectMatches inlineEmpty (recorded inlineEmpty)
    ConcreteSpec.Project.supportedLanguage Driver.productionSSAWork :=
  projectMatches_of (ticks := none) (by cbv) (by decide +kernel)
example : ProjectMatches (some "language-rules-version = '0.1'\n".toUTF8)
    (recorded (some "language-rules-version = '0.1'\n".toUTF8)) ConcreteSpec.Project.supportedLanguage
    Driver.productionSSAWork := projectMatches_of (ticks := none) (by cbv) (by decide +kernel)
example : manifestSelection (some "".toUTF8) = none := by cbv
example : manifestSelection (some "language-rules-version = \"0.01\"\n".toUTF8) = none := by cbv
example : manifestSelection (some "language-rules-version = 1\n".toUTF8) = none := by cbv
example : manifestSelection (pinned "[policy]\n") = none := by cbv
example : manifestSelection (pinned "[tool]\n") = none := by cbv
example : manifestSelection inlineDependencies = none := by cbv
example : manifestSelection (pinned "workspace.members = []\n") = none := by cbv
example : manifestSelection inlineZero = none := by cbv
example : manifestSelection (pinned "budgets.ssa-work-ticks = 1__0\n") = none := by cbv
example : manifestSelection (pinned "budgets.ssa-work-ticks = 01\n") = none := by cbv

open Driver.Project (decodeManifest) in
/-- A manifest pinning 0.2 with a table only a later version could define is refused, and the
refusal is the pin gate's, for its pin: under the 0.1 pin the same table is refused by the schema,
as an unknown table, so the 0.2 manifest's refusal comes from the pin gate, before schema
validation. (The bounded TOML parse reads the table syntax before the pin gate in both cases.) -/
example : manifestSelection (some "language-rules-version = \"0.2\"\n[policy]\nx = 1\n".toUTF8) = none ∧
    (match decodeManifest "language-rules-version = \"0.2\"\n[policy]\nx = 1\n".toUTF8 with
      | .error (.languagePin (.unsupported ⟨0, 2⟩ ⟨0, 1⟩) ⟨25, 30⟩) => true
      | _ => false) = true ∧
    (match decodeManifest "language-rules-version = \"0.1\"\n[policy]\nx = 1\n".toUTF8 with
      | .error (.schema (.unknown (.table ["policy"]) ⟨32, 38⟩)) => true
      | _ => false) = true :=
  ⟨by cbv, by cbv, by cbv⟩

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
example : (match decodeManifest "language-rules-version = \"0.1\"\n[[budgets]]\n".toUTF8 with
    | .error (.schema (.unknown (.arrayTable ["budgets"]) ⟨33, 40⟩)) => true
    | _ => false) = true := by cbv

end Concrete.Certificate
