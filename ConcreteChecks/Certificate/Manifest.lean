import ConcreteChecks.Certificate.Fixtures

/-!
# Certificate controls: Manifest

Controls of `Concrete.Certificate` on project manifests: the SSA work limit one tick above the
default in dotted-key and inline-table forms binds through `ProjectMatches` as the header form
(`raisedManifest_project`) does. The shared helpers (`recorded`, `projectMatches_of`, `pinned`, the
raising manifest in header form, the custom-stack manifest `customStackManifest` and the raising
manifest's refusals) live in `ConcreteChecks.Certificate.Fixtures`. Each decoding is evaluated by
`cbv` and each digest by `decide +kernel`.
-/

namespace ConcreteChecks.Certificate

open Concrete Concrete.Certificate Concrete.Certificate.Controls Concrete.ImageTheorem
  Concrete.ImageTheorem.Sanity

/-! #### Manifest identity, language-rules version and SSA work limit binding

A certificate records the replayed project's manifest identity (`BuildIdentity.manifest`), its
effective language-rules version (`BuildIdentity.languageRules`), its SSA work limit
(`Profile.maxSSAWork`) and its image stack budget (`Profile.maxImageStackBytes`), and the
replay binds all four to the replayed project's root manifest through the compiler's own resolver
(`ProjectMatches`, `Driver.Project.resolve`). The limit controls use one tick above the default,
which also admits `return 20 + 22`, so each refusal in the producer-route controls of
`ConcreteChecks.Certificate` comes from the binding alone: at that limit the registered run
succeeds and, with a manifest selecting it, the certificate passes. The version controls change only the recorded version of a
certificate that passes, and the identity controls only the manifest's bytes or their presence.
Each control records the identity of the manifest it is replayed against unless the identity is
what it changes. -/

/-- Pinned manifests whose rest is an inline table (raw strings: the source scanner reads a brace in
an ordinary string as an interpolation). -/
private def inlineRaised : Option ByteArray := pinned r#"budgets = {ssa-work-ticks=64000001}
"#

/-- The raised limit written through a dotted key and as an inline table: TOML 1.0.0 defines the
same table, so both select the raised limit, as the header form does, and differ from it only in
the manifest identity. -/
example : ProjectMatches (pinned "budgets.ssa-work-ticks = 64000001\n")
    (recorded (pinned "budgets.ssa-work-ticks = 64000001\n")) ConcreteSpec.Project.supportedLanguage
    (Driver.productionSSAWork + 1) Driver.productionImageStackBytes :=
  projectMatches_of (ticks := some (Driver.productionSSAWork + 1)) (stack := none) (by cbv) (by decide +kernel)
example : ProjectMatches inlineRaised
    (recorded inlineRaised) ConcreteSpec.Project.supportedLanguage
    (Driver.productionSSAWork + 1) Driver.productionImageStackBytes :=
  projectMatches_of (ticks := some (Driver.productionSSAWork + 1)) (stack := none) (by cbv) (by decide +kernel)

/-! The manifests `ProjectMatches` accepts at the default limits are in `ManifestBudgets` and
`ManifestPolicy`, and the manifests the resolver refuses in `ManifestRefusals`. The header form of
`[policy] max-stack-bytes` binds through `customStackManifest_project`
(`ConcreteChecks.Certificate.Fixtures`), which the stack-budget replay controls use. -/

end ConcreteChecks.Certificate
