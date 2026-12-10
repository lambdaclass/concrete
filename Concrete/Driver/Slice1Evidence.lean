import Concrete.Driver.Slice1

/-!
# The SSA-pass evidence payload of a Slice 1 run

The evidence for the SSA-pass correspondence of a run is the data `SSAPassPayload`: the digest of
the carrier `buildSSA` hands off, the work beside it, the digest of the carrier the registered SSA
passes hand on and the work they leave. It carries no proof term. A proof term in `Prop` has no
bytes to hash, and propositions that hold are equal, so a digest stated over one would bind
nothing (`ConcreteChecks/StageInterfaces/ZSTErasure.propReplays_accepts_otherRun`).

**Fields.** The payload's fields in declaration order are `SSAPassPayload.toFields`, decoded by
`ofFields`; the two are inverse (`ofFields_toFields`, `toFields_ofFields`). A run's fields are
`runFields`: the digests of its two SSA carriers and the work beside each, or `none` when a
carrier has no digest. The producer's payload is the run's fields decoded (`ssaPassPayload`).

**The check and the theorem.** A payload names a run's endpoints when its fields are the run's
fields (`SSAPassPayload.Names`; field by field, `Names_iff`). `SSAPassPayload.exact_of_names`
states, for every successful driver run of the Slice 1 bundle
`Driver.carriers (passes profile) route input = .ok c`, on either route, the run's endpoints as
the run stores them (`Driver.carriers_ssa`, with no premise on the bundle's equations), and that
every payload naming them carries `SSAPassExact` for them. `SSAPassExact` holds of those endpoints
whatever the payload; the payload's part is to name exactly them.

**Not here.** The digest functions are parameters (`ssaDigest`, partial, so that a carrier
outside the digest's domain fails closed). The payload's tree and bytes, its place in the
receipt, admission of the SSA-pass node, fact order, the record format and the receipt controls
belong to `wip/slice0-step7d4`, which states its own Lean after this branch merges; its
obligations are listed in `docs/compiler/STAGE_INTERFACES.md`, "Obligations for 7d.4".
-/

namespace Concrete.Driver.Slice1

open Concrete.Interfaces ConcreteSpec.StageInterface

/-- **The SSA-pass evidence payload**, over the carrier digest type `G`. `built` and `given` are
the digest of the carrier `buildSSA` hands off and the work beside it. `passed` and `left` are the
digest of the carrier the registered SSA passes hand on and the work they leave. -/
structure SSAPassPayload (G : Type) where
  built : G
  given : Nat
  passed : G
  left : Nat
  deriving DecidableEq

variable {G : Type} {profile : Profile}

/-- **The payload's fields** in declaration order. -/
def SSAPassPayload.toFields (p : SSAPassPayload G) : G × Nat × G × Nat :=
  (p.built, p.given, p.passed, p.left)

/-- The payload whose fields are `fields`. -/
def SSAPassPayload.ofFields (fields : G × Nat × G × Nat) : SSAPassPayload G :=
  ⟨fields.1, fields.2.1, fields.2.2.1, fields.2.2.2⟩

/-- Decoding a payload's fields gives the payload back. -/
theorem SSAPassPayload.ofFields_toFields (p : SSAPassPayload G) : ofFields p.toFields = p := rfl

/-- Every tuple is the fields of the payload decoded from it. -/
theorem SSAPassPayload.toFields_ofFields (fields : G × Nat × G × Nat) :
    (ofFields fields).toFields = fields := rfl

/-- **A run's fields**: the digest of the carrier `buildSSA` hands off and the work beside it,
then the digest of what the SSA passes hand on and the work they leave; `none` when a carrier has
no digest. -/
def runFields (ssaDigest : SSA (sliceLoweringLanguage sliceOne) profile → Option G)
    (built passed : SSA (sliceLoweringLanguage sliceOne) profile × Nat) :
    Option (G × Nat × G × Nat) :=
  match ssaDigest built.1, ssaDigest passed.1 with
  | some b, some q => some (b, built.2, q, passed.2)
  | _, _ => none

/-- **The check**: the payload's fields are the run's fields. -/
def SSAPassPayload.Names
    (ssaDigest : SSA (sliceLoweringLanguage sliceOne) profile → Option G)
    (p : SSAPassPayload G) (built passed : SSA (sliceLoweringLanguage sliceOne) profile × Nat) :
    Prop :=
  runFields ssaDigest built passed = some p.toFields

instance [DecidableEq G] (ssaDigest : SSA (sliceLoweringLanguage sliceOne) profile → Option G)
    (p : SSAPassPayload G) (built passed : SSA (sliceLoweringLanguage sliceOne) profile × Nat) :
    Decidable (p.Names ssaDigest built passed) :=
  inferInstanceAs (Decidable (_ = _))

/-- **The check, field by field**: the two carrier digests and the two work fields. -/
theorem SSAPassPayload.Names_iff
    {ssaDigest : SSA (sliceLoweringLanguage sliceOne) profile → Option G}
    {p : SSAPassPayload G} {built passed : SSA (sliceLoweringLanguage sliceOne) profile × Nat} :
    p.Names ssaDigest built passed ↔
      ssaDigest built.1 = some p.built ∧ p.given = built.2 ∧ ssaDigest passed.1 = some p.passed ∧
        p.left = passed.2 := by
  unfold Names runFields toFields
  cases ssaDigest built.1 <;> cases ssaDigest passed.1 <;> simp [eq_comm]

/-- The payload the producer issues for a run's endpoints: the run's fields, decoded. -/
def ssaPassPayload (ssaDigest : SSA (sliceLoweringLanguage sliceOne) profile → Option G)
    (built passed : SSA (sliceLoweringLanguage sliceOne) profile × Nat) :
    Option (SSAPassPayload G) :=
  (runFields ssaDigest built passed).map SSAPassPayload.ofFields

/-- The payload the producer issues for a run's endpoints names them. -/
theorem ssaPassPayload_names
    {ssaDigest : SSA (sliceLoweringLanguage sliceOne) profile → Option G}
    {built passed : SSA (sliceLoweringLanguage sliceOne) profile × Nat} {p : SSAPassPayload G}
    (issued : ssaPassPayload ssaDigest built passed = some p) :
    p.Names ssaDigest built passed := by
  obtain ⟨fields, run, decoded⟩ := Option.map_eq_some_iff.mp issued
  cases decoded
  exact run

/-- **The producer's work fields are within the profile's SSA work limit.** For a payload the
producer issues at a run of `buildSSA` and the registered SSA passes, the work left is at most the
work given, which is at most `profile.maxSSAWork` (`ssaStage_one_budget`). -/
theorem ssaPassPayload_work_le
    {ssaDigest : SSA (sliceLoweringLanguage sliceOne) profile → Option G}
    {memory : Memory (sliceLoweringLanguage sliceOne) profile}
    {built passed : SSA (sliceLoweringLanguage sliceOne) profile × Nat} {p : SSAPassPayload G}
    (ssaBuilt : (registry (passes profile)).buildSSA.run memory = .ok built)
    (ran : (registry (passes profile)).ssaPasses.run built = .ok passed)
    (issued : ssaPassPayload ssaDigest built passed = some p) :
    p.left ≤ p.given ∧ p.given ≤ profile.maxSSAWork := by
  obtain ⟨-, given, -, left⟩ := SSAPassPayload.Names_iff.mp (ssaPassPayload_names issued)
  obtain ⟨ssa, remaining⟩ := built
  obtain ⟨output, rest⟩ := passed
  obtain ⟨-, -, -, leftLe, givenLe⟩ := ssaStage_one_budget profile ssaBuilt ran
  rw [given, left]
  exact ⟨leftLe, givenLe⟩

/-- **A payload naming a Slice 1 run's endpoints carries `SSAPassExact` for them.** Every
successful driver run of the Slice 1 bundle, `Driver.carriers (passes profile) route input = .ok c`
on either route, has SSA endpoints `built` and `passed`, read from what the run stores
(`Driver.carriers_ssa`): the Memory passes hand on `memory` from `c.memory`, `buildSSA` hands off
`built` from `memory` with `built.1 = c.ssa`, the SSA passes hand on `passed` from `built`,
`buildBIR` hands off the run's BIR carrier `c.bir` from `passed`, and the emitter's output from
what the BIR passes hand on from `c.bir` is `c.output`. Every payload
`p` whose fields are the run's fields (`p.Names ssaDigest built passed`) carries
`SSAPassExact profile built passed`. The bundle's equations come from the run
(`ssaPasses_exact`), not from the caller. `SSAPassExact` holds of these endpoints whatever the
payload; the conclusion is not stated for any other bundle's run, where it can fail
(`ConcreteChecks/StageInterfaces/ZSTErasure.otherBundle_notExact`). -/
theorem SSAPassPayload.exact_of_names
    {ssaDigest : SSA (sliceLoweringLanguage sliceOne) profile → Option G} {route : Route}
    {input : Source} {c : Driver.Carriers sliceOne profile}
    (ran : Driver.carriers (passes profile) route input = .ok c) :
    ∃ memory built passed,
      (registry (passes profile)).memoryPasses.run c.memory = .ok memory ∧
      (registry (passes profile)).buildSSA.run memory = .ok built ∧ built.1 = c.ssa ∧
      (registry (passes profile)).ssaPasses.run built = .ok passed ∧
      (registry (passes profile)).buildBIR.run passed = .ok c.bir ∧
      (∃ bir', (registry (passes profile)).birPasses.run c.bir = .ok bir' ∧
        (registry (passes profile)).emit.run bir' = .ok c.output) ∧
      ∀ p : SSAPassPayload G, p.Names ssaDigest built passed →
        SSAPassExact profile built passed := by
  obtain ⟨memory, built, passed, bir', memoryRan, ssaBuilt, carrier, passedRan, birBuilt,
    birPassed, emitted⟩ := Driver.carriers_ssa (passes profile) route input ran
  exact ⟨memory, built, passed, memoryRan, ssaBuilt, carrier, passedRan, birBuilt,
    ⟨bir', birPassed, emitted⟩,
    fun _ _ => ssaPasses_exact profile ssaBuilt passedRan⟩

end Concrete.Driver.Slice1
