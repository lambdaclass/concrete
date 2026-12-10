import Concrete.Driver.Slice1

/-!
# The SSA-pass evidence payload of a Slice 1 run

The receipt's SSA-pass node names its evidence by a digest. The evidence is the data
`SSAPassPayload`: the digest of the carrier `buildSSA` hands off, the work beside it, the digest
of the carrier the registered SSA passes hand on and the work they leave. It carries no proof
term. A proof term in `Prop` has no bytes to hash, and propositions that hold are equal, so a
digest stated over one would bind nothing. The replay instead reruns the registered SSA passes
from the run's own `buildSSA` output and compares the payload with what they hand on
(`SSAPassPayload.replay`). `SSAPassExact` then comes from the run, not from the evidence
(`RecordedReplays.sound`).

**Wire form.** This module defines no encoding of the payload. Its wire form is the canonical
tree format of `Concrete.Evidence.Tree` on `wip/slice0-step7d4`, the one format in which evidence
records or hashes a structured value: a structure is written through a bijection onto the
right-nested tuple of its fields in declaration order, so with the carrier digest type
`Digest .ssa` the payload's tree is
`node 0 [bytes built, node 0 [nat given, node 0 [bytes passed, nat left]]]`: each digest a
byte-string leaf of exactly 32 bytes and each work field a `nat` leaf. A receipt records the
payloads as a typed field of its own tree, not as byte strings, so the record limits
(`Codecs.recordLimits`, ten LEB128 bytes per number) bound the work fields like every other number
in the record. That instance and field are items 3 and 4 of obligation 3(d) of
`Concrete.SSA.ZSTErasure`. The producer's work fields are at most the profile's SSA work limit
(`ssaPassPayload_work_le`), which the receipt records as a number under the same limit.

**Digests.** Three things stay parameters, because their implementations belong to 7d.4: the
carrier digest type `G`, the carrier digest `ssaDigest` (partial, so that it can fail closed), and
the payload's evidence digest `hash` (on 7d.4, the evidence hash of the payload's canonical
encoding). The receipt-scoped check is `PayloadRecorded hash payloads d p`: the payload `p` is a
member of the receipt's payload list `payloads` and its digest is `d`. The node's digest `d`
replays at a run when a payload recorded for it replays there (`RecordedReplays`), and
`RecordedReplays.sound` returns that membership. The hash assumption is explicit and appears only
where it is used: `Binding hash`, under which equal digests come from equal payloads.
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

variable {G : Type} [DecidableEq G] {profile : Profile}

/-- **What a payload says of a run's SSA endpoints**: the carrier digests and the work, field by
field. -/
def SSAPassPayload.Names
    (ssaDigest : SSA (sliceLoweringLanguage sliceOne) profile → Option G)
    (p : SSAPassPayload G) (built passed : SSA (sliceLoweringLanguage sliceOne) profile × Nat) :
    Prop :=
  ssaDigest built.1 = some p.built ∧ p.given = built.2 ∧ ssaDigest passed.1 = some p.passed ∧
    p.left = passed.2

instance (ssaDigest : SSA (sliceLoweringLanguage sliceOne) profile → Option G)
    (p : SSAPassPayload G) (built passed : SSA (sliceLoweringLanguage sliceOne) profile × Nat) :
    Decidable (p.Names ssaDigest built passed) :=
  inferInstanceAs (Decidable (_ ∧ _))

/-- **Replay of a payload at a run.** Rerun the registered SSA passes from `built`, the run's
`buildSSA` output with the work beside it, and check that the payload names `built` and what the
passes hand on. -/
def SSAPassPayload.replay
    (ssaDigest : SSA (sliceLoweringLanguage sliceOne) profile → Option G)
    (p : SSAPassPayload G) (built : SSA (sliceLoweringLanguage sliceOne) profile × Nat) : Bool :=
  match (registry (passes profile)).ssaPasses.run built with
  | .ok passed => decide (p.Names ssaDigest built passed)
  | .error _ => false

/-- The payload the producer issues for a run's endpoints, or `none` when a carrier has no
digest. -/
def ssaPassPayload (ssaDigest : SSA (sliceLoweringLanguage sliceOne) profile → Option G)
    (built passed : SSA (sliceLoweringLanguage sliceOne) profile × Nat) :
    Option (SSAPassPayload G) :=
  match ssaDigest built.1, ssaDigest passed.1 with
  | some b, some q => some ⟨b, built.2, q, passed.2⟩
  | _, _ => none

/-- The payload the producer issues for a run replays at that run. -/
theorem ssaPassPayload_replays
    {ssaDigest : SSA (sliceLoweringLanguage sliceOne) profile → Option G}
    {built passed : SSA (sliceLoweringLanguage sliceOne) profile × Nat} {p : SSAPassPayload G}
    (ran : (registry (passes profile)).ssaPasses.run built = .ok passed)
    (issued : ssaPassPayload ssaDigest built passed = some p) :
    p.replay ssaDigest built = true := by
  unfold ssaPassPayload at issued
  split at issued
  · rename_i b q hb hq
    cases issued
    unfold SSAPassPayload.replay
    rw [ran]
    exact decide_eq_true ⟨hb, rfl, hq, rfl⟩
  · cases issued

omit [DecidableEq G] in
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
  obtain ⟨ssa, remaining⟩ := built
  obtain ⟨output, left⟩ := passed
  unfold ssaPassPayload at issued
  split at issued
  · cases issued
    obtain ⟨-, -, -, left, given⟩ := ssaStage_one_budget profile ssaBuilt ran
    exact ⟨left, given⟩
  · cases issued

/-- **The receipt-scoped payload check.** The payload `p` is a member of the receipt's payload list
`payloads`, and its evidence digest under `hash` is `d`. -/
def PayloadRecorded {D : Type} (hash : SSAPassPayload G → Option D)
    (payloads : List (SSAPassPayload G)) (d : D) (p : SSAPassPayload G) : Prop :=
  p ∈ payloads ∧ hash p = some d

/-- **The node digest replays at a run, from the receipt's payloads.** A payload recorded in
`payloads` with digest `d` replays at the run whose `buildSSA` handed off `built`. -/
def RecordedReplays {D : Type} (hash : SSAPassPayload G → Option D)
    (ssaDigest : SSA (sliceLoweringLanguage sliceOne) profile → Option G)
    (payloads : List (SSAPassPayload G)) (d : D)
    (built : SSA (sliceLoweringLanguage sliceOne) profile × Nat) : Prop :=
  ∃ p, PayloadRecorded hash payloads d p ∧ p.replay ssaDigest built = true

/-- **Replay soundness.** When a node digest `d` replays from the receipt's payloads at the run
whose `buildSSA` handed off `built`, some payload `p` is recorded in `payloads` with digest `d` and
names the run's endpoints. These are `built` and what the registered SSA passes hand on from it,
and they are related by `SSAPassExact`. -/
theorem RecordedReplays.sound {D : Type} {hash : SSAPassPayload G → Option D}
    {ssaDigest : SSA (sliceLoweringLanguage sliceOne) profile → Option G}
    {payloads : List (SSAPassPayload G)} {d : D}
    {memory : Memory (sliceLoweringLanguage sliceOne) profile}
    {built : SSA (sliceLoweringLanguage sliceOne) profile × Nat}
    (ssaBuilt : (registry (passes profile)).buildSSA.run memory = .ok built)
    (accepted : RecordedReplays hash ssaDigest payloads d built) :
    ∃ (p : SSAPassPayload G) (passed : SSA (sliceLoweringLanguage sliceOne) profile × Nat),
      PayloadRecorded hash payloads d p ∧
      (registry (passes profile)).ssaPasses.run built = .ok passed ∧
      SSAPassExact profile built passed ∧ p.Names ssaDigest built passed := by
  obtain ⟨p, recorded, replayed⟩ := accepted
  unfold SSAPassPayload.replay at replayed
  split at replayed
  · rename_i passed ran
    exact ⟨p, passed, recorded, ran, ssaPasses_exact profile ssaBuilt ran,
      of_decide_eq_true replayed⟩
  · cases replayed

/-- The payload digest binds: two payloads with the same digest are equal. On 7d.4 it follows,
for the evidence hash of the payload's canonical encoding, from the injectivity of that encoding
and the catalog premise `P_digest_binding` for the evidence domain. -/
def Binding {D : Type} (hash : SSAPassPayload G → Option D) : Prop :=
  ∀ p p' d, hash p = some d → hash p' = some d → p = p'

end Concrete.Driver.Slice1
