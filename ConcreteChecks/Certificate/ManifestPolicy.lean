import ConcreteChecks.Certificate.Manifest

/-!
# Certificate controls: ManifestPolicy

Controls of `Concrete.Certificate`: project manifests that `ProjectMatches` accepts through
`[policy]` tables and `[policy] max-stack-bytes`; each decoding is evaluated by `cbv` and each
digest by `decide +kernel` (`projectMatches_of`).

Moved from `Concrete.Certificate` (2026-12-10) so that the production module elaborates without
its controls. Statements and proofs are unchanged; the helpers another module of
`ConcreteChecks.Certificate` uses are no longer `private`.
-/

namespace ConcreteChecks.Certificate

open Concrete Concrete.Certificate Concrete.Certificate.Controls

/-! An empty `[policy]` table, written as a header or as an inline table, gives single-file mode's
version and limits (`projectMatches_standalone`); `[policy] max-stack-bytes` in dotted-key and
inline-table forms, as in the header form (`customStackManifest_project`), binds the effective
image stack budget (`Driver.imageStackBytesOf`), the default written in full included. They differ
from single-file mode only in the manifest identity they bind. Each is evaluated on its own. -/

private def inlinePolicyEmpty : Option ByteArray := pinned r#"policy = {}
"#
private def inlinePolicyStack : Option ByteArray := pinned r#"policy = { max-stack-bytes = 4096 }
"#

example : ProjectMatches (pinned "[policy]\n") (recorded (pinned "[policy]\n"))
    ConcreteSpec.Project.supportedLanguage Driver.productionSSAWork Driver.productionImageStackBytes :=
  projectMatches_of (ticks := none) (stack := none) (by cbv) (by decide +kernel)
example : ProjectMatches inlinePolicyEmpty (recorded inlinePolicyEmpty)
    ConcreteSpec.Project.supportedLanguage Driver.productionSSAWork Driver.productionImageStackBytes :=
  projectMatches_of (ticks := none) (stack := none) (by cbv) (by decide +kernel)
example : ProjectMatches (pinned "policy.max-stack-bytes = 4096\n")
    (recorded (pinned "policy.max-stack-bytes = 4096\n")) ConcreteSpec.Project.supportedLanguage
    Driver.productionSSAWork 4096 :=
  projectMatches_of (ticks := none) (stack := some 4096) (by cbv) (by decide +kernel)
example : ProjectMatches inlinePolicyStack (recorded inlinePolicyStack)
    ConcreteSpec.Project.supportedLanguage Driver.productionSSAWork 4096 :=
  projectMatches_of (ticks := none) (stack := some 4096) (by cbv) (by decide +kernel)
example : ProjectMatches (pinned "policy.max-stack-bytes = 8_388_608\n")
    (recorded (pinned "policy.max-stack-bytes = 8_388_608\n")) ConcreteSpec.Project.supportedLanguage
    Driver.productionSSAWork Driver.productionImageStackBytes :=
  projectMatches_of (ticks := none) (stack := some 8388608) (by cbv) (by decide +kernel)

end ConcreteChecks.Certificate
