import Concrete.Certificate

/-!
# Certificate controls: Manifest

Controls of `Concrete.Certificate` on project manifests, and the helpers the other manifest modules
use (`recorded`, `projectMatches_of`, `pinned`): the SSA work limit one tick above the default in
header, dotted-key and inline-table forms binds through `ProjectMatches`, as does the header form
of `[policy] max-stack-bytes`, and the raising manifest without a pin or with an unsupported pin
is refused by `manifestSelection`. Each decoding is evaluated by `cbv` and each digest by
`decide +kernel`.

Moved from `Concrete.Certificate` (2026-12-10) so that the production module elaborates without
its controls. Statements and proofs are unchanged; the helpers another module of
`ConcreteChecks.Certificate` uses are no longer `private`.
-/

namespace ConcreteChecks.Certificate

open Concrete Concrete.Certificate Concrete.ImageTheorem Concrete.ImageTheorem.Sanity

/-! #### Manifest identity, language-rules version and SSA work limit binding

A certificate records the replayed project's manifest identity (`BuildIdentity.manifest`), its
effective language-rules version (`BuildIdentity.languageRules`) and its SSA work limit
(`Profile.maxSSAWork`), and the replay binds all three to the replayed project's root manifest
through the compiler's own resolver (`ProjectMatches`, `Driver.Project.resolve`). The limit controls
use one tick above the default, which also admits `return 20 + 22`, so each refusal in
`ConcreteChecks.Certificate.ManifestReplay` comes from the binding alone: at that limit the registered run succeeds and, with a manifest selecting
it, the certificate passes. The version controls change only the recorded version of a
certificate that passes, and the identity controls only the manifest's bytes or their presence.
Each control records the identity of the manifest it is replayed against unless the identity is
what it changes. -/

open Driver.Project (ManifestIdentity) in
/-- The identity a test certificate records for `manifest` (`ManifestIdentity.of?`). -/
def recorded (manifest : Option ByteArray) : ManifestIdentity :=
  (ManifestIdentity.of? manifest).getD .absent

/-- A manifest whose bytes decode to the supported version and the SSA work limit `ticks`, and whose
digest SHA-256 computes, binds its identity, the supported version and the effective limit, through
the resolver (`Driver.Project.resolve_ok`). Controls evaluate the decoding (`cbv`) and the digest
(`decide +kernel`) apart. -/
theorem projectMatches_of {bytes : ByteArray} {ticks stack : Option Nat}
    (decodes : (Driver.Project.decodeManifest bytes).toOption.map
      (fun d => (d.1, d.2.ssaWorkTicks, d.2.maxStackBytes)) =
        some (ConcreteSpec.Project.supportedLanguage, ticks, stack))
    (hashed : (Driver.Project.ManifestIdentity.of? (some bytes)).isSome = true) :
    ProjectMatches (some bytes) (recorded (some bytes)) ConcreteSpec.Project.supportedLanguage
      (ticks.getD Driver.productionSSAWork) (stack.getD Driver.productionImageStackBytes) := by
  cases decoded : Driver.Project.decodeManifest bytes with
  | error _ => simp [decoded, Except.toOption] at decodes
  | ok d =>
    obtain ⟨version, settings⟩ := d
    simp only [decoded, Except.toOption, Option.map_some, Option.some.injEq, Prod.mk.injEq] at decodes
    obtain ⟨rfl, ticksEq, stackEq⟩ := decodes
    obtain ⟨identity, hash⟩ := Option.isSome_iff_exists.mp hashed
    unfold ProjectMatches manifestSelection recorded
    rw [Driver.Project.resolve_ok decoded hash, hash]
    simp [Except.toOption, Driver.ssaWorkOf, Driver.imageStackBytesOf, ticksEq, stackEq]

/-- A pinned root manifest whose remaining text is `rest`. -/
def pinned (rest : String) : Option ByteArray :=
  some ("language-rules-version = \"0.1\"\n" ++ rest).toUTF8

/-- Pinned manifests whose rest is an inline table (raw strings: the source scanner reads a brace in
an ordinary string as an interpolation). -/
private def inlineRaised : Option ByteArray := pinned r#"budgets = {ssa-work-ticks=64000001}
"#

/-- The root manifest that raises the SSA work limit one tick above the default. -/
def raisedManifest : Option ByteArray := pinned "[budgets]\nssa-work-ticks = 64000001\n"

theorem raisedManifest_project :
    ProjectMatches raisedManifest (recorded raisedManifest) ConcreteSpec.Project.supportedLanguage
      (Driver.productionSSAWork + 1) :=
  projectMatches_of (ticks := some (Driver.productionSSAWork + 1)) (stack := none) (by cbv) (by decide +kernel)

/-- The raised limit written through a dotted key and as an inline table: TOML 1.0.0 defines the
same table, so both select the raised limit, as the header form does, and differ from it only in
the manifest identity. -/
example : ProjectMatches (pinned "budgets.ssa-work-ticks = 64000001\n")
    (recorded (pinned "budgets.ssa-work-ticks = 64000001\n")) ConcreteSpec.Project.supportedLanguage
    (Driver.productionSSAWork + 1) :=
  projectMatches_of (ticks := some (Driver.productionSSAWork + 1)) (stack := none) (by cbv) (by decide +kernel)
example : ProjectMatches inlineRaised
    (recorded inlineRaised) ConcreteSpec.Project.supportedLanguage
    (Driver.productionSSAWork + 1) :=
  projectMatches_of (ticks := some (Driver.productionSSAWork + 1)) (stack := none) (by cbv) (by decide +kernel)

/-! The manifests `ProjectMatches` accepts at the default limits are in `ManifestBudgets` and
`ManifestPolicy`, and the manifests the resolver refuses in `ManifestRefusals`. The header form of
`[policy] max-stack-bytes`, which the replay controls use: -/

def customStackManifest : Option ByteArray := pinned "[policy]\nmax-stack-bytes = 4096\n"

theorem customStackManifest_project :
    ProjectMatches customStackManifest (recorded customStackManifest)
      ConcreteSpec.Project.supportedLanguage Driver.productionSSAWork 4096 :=
  projectMatches_of (ticks := none) (stack := some 4096) (by cbv) (by decide +kernel)

/-- The raising manifest without its pin. -/
def unpinnedRaised : Option ByteArray := some "[budgets]\nssa-work-ticks = 64000001\n".toUTF8

/-- The raising manifest pinning the unsupported version 0.2. -/
def unsupportedRaised : Option ByteArray :=
  some "language-rules-version = \"0.2\"\n[budgets]\nssa-work-ticks = 64000001\n".toUTF8

theorem unpinnedRaised_refused : manifestSelection unpinnedRaised = none := by cbv
theorem unsupportedRaised_refused : manifestSelection unsupportedRaised = none := by cbv

end ConcreteChecks.Certificate
