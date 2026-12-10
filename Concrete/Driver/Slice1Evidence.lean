import Concrete.Driver.Slice1

/-!
# The SSA-pass evidence payload of a Slice 1 run

The receipt's SSA-pass node names its evidence by a digest. The evidence is the data
`SSAPassPayload`: the digest of the carrier `buildSSA` hands off, the work beside it, the digest
of the carrier the registered SSA passes hand on and the work they leave. It carries no proof
term. A proof term in `Prop` has no bytes to hash, and propositions that hold are equal, so a
digest stated over one would bind nothing.

**Which run.** The payload is checked against the endpoints of a run of the Slice 1 bundle: the
carrier its `buildSSA` hands off and what its SSA passes hand on (`RecordedReplays`). The check
runs no pass bundle of its own; it reads the endpoints it is given. `RecordedReplays.sound` states
replay soundness at a run of the Slice 1 bundle `passes profile`, with no premise on which bundle
ran, and `RecordedReplays.sound_run` at every successful driver run of that bundle
(`Driver.carriers (passes profile) route input = .ok c`), whose endpoints `Driver.carriers_ssa`
extracts. Both conclude `SSAPassExact`: no correspondence is concluded without it. That the run a
receipt's selection makes is this run is the registration contract of `wip/slice0-step7d4`
(`docs/compiler/STAGE_INTERFACES.md`, "SSA-pass receipt contract for 7d.4").

**Wire form.** The payload's encoder input is its fields in declaration order
(`SSAPassPayload.toFields`, decoded by `ofFields`, a bijection by `ofFields_toFields` and
`toFields_ofFields`), the tuple the canonical tree format of `Concrete.Evidence.Tree` on
`wip/slice0-step7d4` writes a structure through (`Canonical.ofEquiv`). With the carrier digest
type `Digest .ssa` the payload's tree is
`node 0 [bytes built, node 0 [nat given, node 0 [bytes passed, nat left]]]`: each digest a
byte-string leaf of exactly 32 bytes and each work field a `nat` leaf. This module defines no
other encoding; the tree, its bytes and the receipt field that records the payloads belong to
7d.4 and are on its contract. The producer's work fields are at most the profile's SSA work limit
(`ssaPassPayload_work_le`).

**Digests.** Three things stay parameters, because their implementations belong to 7d.4: the
carrier digest type `G`, the carrier digest `ssaDigest` (partial, so that it can fail closed), and
the payload's evidence digest `hash` (on 7d.4, `Digest.shaList .evidence` of the payload's
canonical encoding). The receipt-scoped check is `PayloadRecorded hash payloads d p`: the payload `p` is a
member of the receipt's payload list `payloads` and its digest is `d`; under an injective encoding
this is membership of `p`'s canonical bytes in `payloadBytes`, the list's bytes
(`PayloadRecorded.bytes_iff`). The node's digest `d` replays at a run when a payload recorded with
digest `d` names the run's endpoints (`RecordedReplays`). The hash assumption is explicit and
appears only where it is used: `Binding hash`, under which equal digests come from equal payloads.

**List policy.** The receipt's payload list must be used, once and in order (`PayloadsUsed`): the
payloads' digests, in list order, are a sublist of the SSA-pass nodes' digests in graph order. A
payload no node names is refused, a payload repeated is refused when the nodes' digests are
distinct (`PayloadsUsed.nodup`), and the order
is the nodes'. That every node has a payload is the separate check `RecordedReplays`, so a
receipt missing its payload and a receipt with an extra one are refused by different checks. Two
distinct payloads with one digest cannot both be recorded for one node, because the sublist
matches each node digest once; whether they could exist at all is `Binding`.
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

/-- **The payload's encoder input**: its fields in declaration order, as the right-nested tuple
the canonical tree format writes a structure through (`Canonical.ofEquiv` on
`wip/slice0-step7d4`, over `ofFields`, `toFields` and `ofFields_toFields`). With `G := Digest .ssa`
the payload's tree is `node 0 [bytes built, node 0 [nat given, node 0 [bytes passed, nat left]]]`. -/
def SSAPassPayload.toFields (p : SSAPassPayload G) : G × Nat × G × Nat :=
  (p.built, p.given, p.passed, p.left)

/-- The payload whose fields are `fields`: the decoder's last step, after the tuple is read. -/
def SSAPassPayload.ofFields (fields : G × Nat × G × Nat) : SSAPassPayload G :=
  ⟨fields.1, fields.2.1, fields.2.2.1, fields.2.2.2⟩

/-- Decoding a payload's fields gives the payload back. -/
theorem SSAPassPayload.ofFields_toFields (p : SSAPassPayload G) : ofFields p.toFields = p := rfl

/-- Every tuple is the fields of the payload decoded from it, so the decoder accepts no tuple the
encoder does not write. -/
theorem SSAPassPayload.toFields_ofFields (fields : G × Nat × G × Nat) :
    (ofFields fields).toFields = fields := rfl

/-- **What a payload says of a run's SSA endpoints**: the carrier digests and the work, field by
field. -/
def SSAPassPayload.Names
    (ssaDigest : SSA (sliceLoweringLanguage sliceOne) profile → Option G)
    (p : SSAPassPayload G) (built passed : SSA (sliceLoweringLanguage sliceOne) profile × Nat) :
    Prop :=
  ssaDigest built.1 = some p.built ∧ p.given = built.2 ∧ ssaDigest passed.1 = some p.passed ∧
    p.left = passed.2

instance [DecidableEq G] (ssaDigest : SSA (sliceLoweringLanguage sliceOne) profile → Option G)
    (p : SSAPassPayload G) (built passed : SSA (sliceLoweringLanguage sliceOne) profile × Nat) :
    Decidable (p.Names ssaDigest built passed) :=
  inferInstanceAs (Decidable (_ ∧ _))

/-- The payload the producer issues for a run's endpoints, or `none` when a carrier has no
digest. -/
def ssaPassPayload (ssaDigest : SSA (sliceLoweringLanguage sliceOne) profile → Option G)
    (built passed : SSA (sliceLoweringLanguage sliceOne) profile × Nat) :
    Option (SSAPassPayload G) :=
  match ssaDigest built.1, ssaDigest passed.1 with
  | some b, some q => some ⟨b, built.2, q, passed.2⟩
  | _, _ => none

/-- The payload the producer issues for a run's endpoints names them. -/
theorem ssaPassPayload_names
    {ssaDigest : SSA (sliceLoweringLanguage sliceOne) profile → Option G}
    {built passed : SSA (sliceLoweringLanguage sliceOne) profile × Nat} {p : SSAPassPayload G}
    (issued : ssaPassPayload ssaDigest built passed = some p) :
    p.Names ssaDigest built passed := by
  unfold ssaPassPayload at issued
  split at issued
  · rename_i b q hb hq
    cases issued
    exact ⟨hb, rfl, hq, rfl⟩
  · cases issued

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

/-- **The canonical bytes of the receipt's payloads**, under the payload encoding `encode` (on
7d.4, `Canonical.encode`): a view of the typed list, computed from it, not a second list. -/
def payloadBytes {B : Type} (encode : SSAPassPayload G → B) (payloads : List (SSAPassPayload G)) :
    List B :=
  payloads.map encode

/-- **Membership by canonical bytes.** Under an injective encoding, a payload is recorded exactly
when its canonical bytes are among the canonical bytes of the receipt's payloads and its digest is
`d`. -/
theorem PayloadRecorded.bytes_iff {B D : Type} {encode : SSAPassPayload G → B}
    (injective : Function.Injective encode) {hash : SSAPassPayload G → Option D}
    {payloads : List (SSAPassPayload G)} {d : D} {p : SSAPassPayload G} :
    PayloadRecorded hash payloads d p ↔ encode p ∈ payloadBytes encode payloads ∧ hash p = some d := by
  unfold PayloadRecorded payloadBytes
  rw [List.mem_map]
  constructor
  · exact fun ⟨member, hashed⟩ => ⟨⟨p, member, rfl⟩, hashed⟩
  · exact fun ⟨⟨q, member, same⟩, hashed⟩ => ⟨injective same ▸ member, hashed⟩

/-- **The node digest replays at a run, from the receipt's payloads.** A payload recorded in
`payloads` with digest `d` names `built` and `passed`, the endpoints of the run being checked:
what its `buildSSA` hands off and what its SSA passes hand on from that. The check reads the
endpoints it is given; it runs no pass bundle of its own. -/
def RecordedReplays {D : Type} (hash : SSAPassPayload G → Option D)
    (ssaDigest : SSA (sliceLoweringLanguage sliceOne) profile → Option G)
    (payloads : List (SSAPassPayload G)) (d : D)
    (built passed : SSA (sliceLoweringLanguage sliceOne) profile × Nat) : Prop :=
  ∃ p, PayloadRecorded hash payloads d p ∧ p.Names ssaDigest built passed

/-- `RecordedReplays` is decided by the bounded existential over the payload list. -/
instance [DecidableEq G] {D : Type} [DecidableEq D] (hash : SSAPassPayload G → Option D)
    (ssaDigest : SSA (sliceLoweringLanguage sliceOne) profile → Option G)
    (payloads : List (SSAPassPayload G)) (d : D)
    (built passed : SSA (sliceLoweringLanguage sliceOne) profile × Nat) :
    Decidable (RecordedReplays hash ssaDigest payloads d built passed) :=
  decidable_of_iff (∃ p ∈ payloads, hash p = some d ∧ p.Names ssaDigest built passed)
    ⟨fun ⟨p, member, hashed, names⟩ => ⟨p, ⟨member, hashed⟩, names⟩,
      fun ⟨p, ⟨member, hashed⟩, names⟩ => ⟨p, member, hashed, names⟩⟩

/-- **Replay soundness at a Slice 1 run.** Let `built` be what the Slice 1 bundle's `buildSSA`
hands off and `passed` what its SSA passes hand on from `built`. When the node digest `d` replays
from the payload list `payloads` at these endpoints, some payload `p` is recorded in `payloads`
with digest `d`, names both, and they are related by `SSAPassExact`. The theorem has no premise on
which bundle ran: its run is the Slice 1 bundle's (`passes profile`), and `SSAPassExact` holds of
that run's endpoints only (`ConcreteChecks/StageInterfaces/ZSTErasure.otherInstance_refused`). -/
theorem RecordedReplays.sound {D : Type} {hash : SSAPassPayload G → Option D}
    {ssaDigest : SSA (sliceLoweringLanguage sliceOne) profile → Option G}
    {payloads : List (SSAPassPayload G)} {d : D}
    {memory : Memory (sliceLoweringLanguage sliceOne) profile}
    {built passed : SSA (sliceLoweringLanguage sliceOne) profile × Nat}
    (ssaBuilt : (registry (passes profile)).buildSSA.run memory = .ok built)
    (ran : (registry (passes profile)).ssaPasses.run built = .ok passed)
    (accepted : RecordedReplays hash ssaDigest payloads d built passed) :
    ∃ p, PayloadRecorded hash payloads d p ∧ p.Names ssaDigest built passed ∧
      SSAPassExact profile built passed := by
  obtain ⟨p, recorded, names⟩ := accepted
  exact ⟨p, recorded, names, ssaPasses_exact profile ssaBuilt ran⟩

/-- **Replay soundness at a driver run of the Slice 1 bundle**, on either route. Every successful
run `Driver.carriers (passes profile) route input = .ok c` has SSA endpoints `built` and `passed`
(`Driver.carriers_ssa`): `built.1` is the run's carrier `c.ssa`, the SSA passes hand on `passed`
from `built`, and `buildBIR` builds the run's `c.bir` from `passed`. `SSAPassExact` relates them,
and a node digest that replays from any payload list at them has a recorded payload with that
digest naming both. -/
theorem RecordedReplays.sound_run {D : Type} {hash : SSAPassPayload G → Option D}
    {ssaDigest : SSA (sliceLoweringLanguage sliceOne) profile → Option G} {route : Route}
    {input : Source} {c : Driver.Carriers sliceOne profile}
    (ran : Driver.carriers (passes profile) route input = .ok c) :
    ∃ built passed, built.1 = c.ssa ∧ (registry (passes profile)).ssaPasses.run built = .ok passed ∧
      (registry (passes profile)).buildBIR.run passed = .ok c.bir ∧
      SSAPassExact profile built passed ∧
      ∀ (payloads : List (SSAPassPayload G)) (d : D),
        RecordedReplays hash ssaDigest payloads d built passed →
        ∃ p, PayloadRecorded hash payloads d p ∧ p.Names ssaDigest built passed := by
  obtain ⟨memory, built, passed, ssaBuilt, carrier, passedRan, birBuilt⟩ :=
    Driver.carriers_ssa (passes profile) route input ran
  exact ⟨built, passed, carrier, passedRan, birBuilt, ssaPasses_exact profile ssaBuilt passedRan,
    fun _ _ accepted => accepted⟩

/-- **The receipt's payload list is used, once, in order.** The payloads' digests, in list order,
form a sublist of `digests`, the digests of the receipt's SSA-pass nodes in graph order. So every
payload is the payload of some node (no unused payload), no node's digest is matched by more
payloads than it occurs (`PayloadsUsed.nodup`: no duplicate payload), and the payloads follow the
nodes' order. That every node's digest has a payload is `RecordedReplays`, not this check. -/
def PayloadsUsed {D : Type} (hash : SSAPassPayload G → Option D)
    (payloads : List (SSAPassPayload G)) (digests : List D) : Prop :=
  (payloads.map hash).Sublist (digests.map some)

instance {D : Type} [DecidableEq D] (hash : SSAPassPayload G → Option D)
    (payloads : List (SSAPassPayload G)) (digests : List D) :
    Decidable (PayloadsUsed hash payloads digests) :=
  inferInstanceAs (Decidable (List.Sublist _ _))

/-- Every payload of a used list has the digest of some node. -/
theorem PayloadsUsed.used {D : Type} {hash : SSAPassPayload G → Option D}
    {payloads : List (SSAPassPayload G)} {digests : List D}
    (used : PayloadsUsed hash payloads digests) {p : SSAPassPayload G} (member : p ∈ payloads) :
    ∃ d ∈ digests, hash p = some d := by
  obtain ⟨d, member', hashed⟩ := List.mem_map.mp (List.Sublist.mem (List.mem_map_of_mem member) used)
  exact ⟨d, member', hashed.symm⟩

/-- A used list has no duplicate payload when the nodes' digests are distinct (on 7d.4 there is
at most one SSA-pass node, since `OrderedGraph` makes obligations unique). -/
theorem PayloadsUsed.nodup {D : Type} {hash : SSAPassPayload G → Option D}
    {payloads : List (SSAPassPayload G)} {digests : List D}
    (used : PayloadsUsed hash payloads digests) (distinct : digests.Nodup) : payloads.Nodup := by
  have hashes : (payloads.map hash).Nodup :=
    List.Sublist.nodup used (List.Pairwise.map some (fun _ _ ne same => ne (Option.some.inj same)) distinct)
  exact List.Pairwise.of_map hash (fun _ _ ne same => ne (congrArg hash same)) hashes

/-- The payload digest binds: two payloads with the same digest are equal. On 7d.4 it follows,
for the evidence hash of the payload's canonical encoding, from the injectivity of that encoding
and the catalog premise `P_digest_binding` for the evidence domain. -/
def Binding {D : Type} (hash : SSAPassPayload G → Option D) : Prop :=
  ∀ p p' d, hash p = some d → hash p' = some d → p = p'

end Concrete.Driver.Slice1
