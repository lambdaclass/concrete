import ConcreteChecks.Certificate.Manifest

/-!
# Certificate controls: ManifestBudgets

Controls of `Concrete.Certificate`: project manifests that `ProjectMatches` accepts at the default
SSA work limit and image stack budget, through the language-rules pin, `[budgets]` tables and the
default `budgets.ssa-work-ticks` in each TOML integer form; each decoding is evaluated by `cbv` and
each digest by `decide +kernel` (`projectMatches_of`).

Moved from `Concrete.Certificate` (2026-12-10) so that the production module elaborates without
its controls. Statements and proofs are unchanged; the helpers another module of
`ConcreteChecks.Certificate` uses are no longer `private`. The explicit
default written with `+`, in octal and in binary was added after the move; the octal and binary
controls raise `maxRecDepth` to 2048, which their `decide +kernel` exceeds at the default.
-/

namespace ConcreteChecks.Certificate

open Concrete Concrete.Certificate Concrete.Certificate.Controls

/-! A pin alone, an omitted key and an empty `[budgets]` table, written as a header or as an inline
table, and the explicit default in each TOML integer form (decimal, signed with `+`, with
underscores, hexadecimal, octal, binary) give single-file mode's version and limits
(`projectMatches_standalone`), so they select identical profiles; every TOML string form of the pin
decodes to the same version. They differ from single-file mode only in the manifest identity they
bind. Each is evaluated on its own. -/

private def inlineEmpty : Option ByteArray := pinned r#"budgets = {}
"#

example : ProjectMatches (pinned "") (recorded (pinned "")) ConcreteSpec.Project.supportedLanguage
    Driver.productionSSAWork Driver.productionImageStackBytes := projectMatches_of (ticks := none) (stack := none) (by cbv) (by decide +kernel)
example : ProjectMatches (pinned "[budgets]\n") (recorded (pinned "[budgets]\n"))
    ConcreteSpec.Project.supportedLanguage Driver.productionSSAWork Driver.productionImageStackBytes :=
  projectMatches_of (ticks := none) (stack := none) (by cbv) (by decide +kernel)
example : ProjectMatches (pinned "budgets.ssa-work-ticks = 64000000\n")
    (recorded (pinned "budgets.ssa-work-ticks = 64000000\n")) ConcreteSpec.Project.supportedLanguage
    Driver.productionSSAWork Driver.productionImageStackBytes := projectMatches_of (ticks := some 64000000) (stack := none) (by cbv) (by decide +kernel)
example : ProjectMatches (pinned "budgets.ssa-work-ticks = 64_000_000\n")
    (recorded (pinned "budgets.ssa-work-ticks = 64_000_000\n")) ConcreteSpec.Project.supportedLanguage
    Driver.productionSSAWork Driver.productionImageStackBytes := projectMatches_of (ticks := some 64000000) (stack := none) (by cbv) (by decide +kernel)
example : ProjectMatches (pinned "budgets.ssa-work-ticks = 0x3D09000\n")
    (recorded (pinned "budgets.ssa-work-ticks = 0x3D09000\n")) ConcreteSpec.Project.supportedLanguage
    Driver.productionSSAWork Driver.productionImageStackBytes := projectMatches_of (ticks := some 64000000) (stack := none) (by cbv) (by decide +kernel)
example : ProjectMatches (pinned "budgets.ssa-work-ticks = +64000000\n")
    (recorded (pinned "budgets.ssa-work-ticks = +64000000\n")) ConcreteSpec.Project.supportedLanguage
    Driver.productionSSAWork Driver.productionImageStackBytes := projectMatches_of (ticks := some 64000000) (stack := none) (by cbv) (by decide +kernel)
set_option maxRecDepth 2048 in
example : ProjectMatches (pinned "budgets.ssa-work-ticks = 0o364110000\n")
    (recorded (pinned "budgets.ssa-work-ticks = 0o364110000\n")) ConcreteSpec.Project.supportedLanguage
    Driver.productionSSAWork Driver.productionImageStackBytes := projectMatches_of (ticks := some 64000000) (stack := none) (by cbv) (by decide +kernel)
set_option maxRecDepth 2048 in
example : ProjectMatches (pinned "budgets.ssa-work-ticks = 0b11110100001001000000000000\n")
    (recorded (pinned "budgets.ssa-work-ticks = 0b11110100001001000000000000\n")) ConcreteSpec.Project.supportedLanguage
    Driver.productionSSAWork Driver.productionImageStackBytes := projectMatches_of (ticks := some 64000000) (stack := none) (by cbv) (by decide +kernel)
example : ProjectMatches inlineEmpty (recorded inlineEmpty)
    ConcreteSpec.Project.supportedLanguage Driver.productionSSAWork Driver.productionImageStackBytes :=
  projectMatches_of (ticks := none) (stack := none) (by cbv) (by decide +kernel)
example : ProjectMatches (some "language-rules-version = '0.1'\n".toUTF8)
    (recorded (some "language-rules-version = '0.1'\n".toUTF8)) ConcreteSpec.Project.supportedLanguage
    Driver.productionSSAWork Driver.productionImageStackBytes := projectMatches_of (ticks := none) (stack := none) (by cbv) (by decide +kernel)

end ConcreteChecks.Certificate
