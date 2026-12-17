import Concrete.Evidence.Schema
import Concrete.Evidence.Records
import Concrete.Driver.Slice1Registration
import Concrete.Driver.BuildRefusal
import ConcreteSpec.CoreEquations

/-!
# The evidence checks

The checks of the evidence schema (`Concrete.Evidence.Schema`: the pre-link certificate, the
refusal certificate, the executable note and the receipt; R-0743 step 7d.4, the decision and the
kernel replay design are in `Concrete.Evidence.Codecs`). Every check is the fail-closed equation
`Evidence.Digest.sha d payload = some recorded` over the recomputed or read payload, the one hash
route: a payload outside SHA-256's domain has no digest and fails every check. Every carrier
digest hashes the carrier's canonical encoding (`Wire.Canonical.payload`, through
the fixed carrier codecs of `Concrete.Evidence.Carriers`, ISS-0160), and every record digest or
note hashes the record's canonical encoding (`Concrete.Evidence.Records`). No registration supplies
an encoder: a claim registers only the reader of its checked evidence (`ClaimEvidence`),
and its format is the library's record format (`Evidence.Records.format`).
-/

namespace Concrete.Certificate

open ImageTheorem

open Concrete.Evidence (Digest DigestDomain Sha256Collision)
open Concrete.Evidence.Wire.Canonical (payload payload_injective payload_ne_of)

/-- The registered Slice 0 BIR carrier at `profile` (`Driver.Carriers.bir`). -/
abbrev RegistryBIR (profile : Interfaces.Profile) :=
  Interfaces.BIR (Interfaces.sliceLoweringLanguage ConcreteSpec.StageInterface.slice0) profile

/-- What a claim at `slice` registers besides its instance and statement: the reader of its evidence,
relating an evidence digest to the proposition it establishes. It reads the evidence of kernel-checked
nodes (`Checked`) and of the final-image node of an image-validated binding (`ImageBindingReplays`),
which is compiler-checked (`ImageBinding.finalEvidence`): `NativeImage.Receipt.imageEvidence` is the
reader of those receipts. A reader says what the digest is evidence for, not what checked it; the node's
`EdgeEvidence` says that. It holds no encoder: the carriers' and the records' encodings are fixed
(`Evidence.Carriers`, `Evidence.Records`), so no registration can choose another. -/
structure ClaimEvidence (_slice : ConcreteSpec.StageInterface.Slice) where
  evidence : Digest .evidence → Prop → Prop

/-- A registration build and replay share, over claim evidence readers (`Driver.ClaimRegistry`). -/
abbrev ClaimRegistry := Driver.ClaimRegistry ClaimEvidence

/-- The selection build and replay share at a key and a full profile of its backend
(`Driver.ClaimSelection`, made by `Driver.selectClaim`). -/
abbrev ClaimSelection (key : Driver.InstanceKey) (p : Driver.ProfileFor key.backend) :=
  Driver.ClaimSelection ClaimEvidence key p

/-- The format of every claim: the library's record format (`Evidence.Records.format`). -/
def ClaimEvidence.format {slice : ConcreteSpec.StageInterface.Slice} (_ : ClaimEvidence slice) : Nat :=
  Evidence.Records.format

/-- The Slice 0 registration over a Slice 0 evidence reader (`Driver.slice0Claims`): every claim in
the library's record format. -/
def slice0Claims (reader : ClaimEvidence ConcreteSpec.StageInterface.slice0) : ClaimRegistry :=
  Driver.slice0Claims ClaimEvidence.format reader

/-- The Slice 1 registration over a Slice 1 evidence reader (`Driver.slice1Claims`): the Slice 1
bundle at every Slice 1 key, every claim in the library's record format. -/
def slice1Claims (reader : ClaimEvidence ConcreteSpec.StageInterface.sliceOne) : ClaimRegistry :=
  Driver.slice1Claims ClaimEvidence.format reader

/-- Build identity and binary resolution are supplied by the replay environment, which
must verify the exact compiler, spec and external tool binaries. -/
structure ReplayContext where
  compiler : ByteArray
  spec : ByteArray
  resolve : ToolResolver
  commands : List ReplayCommand
  executionTrust : List String

def ToolPinsMatch (ctx : ReplayContext) (c : PreLinkCertificate) : Prop :=
  c.tools.map (·.invocation) = c.profile.tools ∧
  ∀ pin ∈ c.tools, ∃ bytes, ctx.resolve pin.invocation = some bytes ∧
    Digest.sha .tool bytes = some pin.binary

/-- The handoff roles of the LCB plan, in the order its steps run them (`Native.lcbPlan`): the body
assembly, the runtime lowering, the runtime assembly and the link. -/
def lcbRoles : List ToolRole := [.bodyAssembler, .runtimeLowering, .runtimeAssembler, .linker]

/-- The handoff roles of the LLVM plan, in the order its steps run them (`Native.llvmPlan`): the
component object, the launcher object and the link. -/
def llvmRoles : List ToolRole := [.llvmComponentObject, .llvmLauncherObject, .linker]

/-- **A production profile with its tool pins**: the profile `concrete build` records at its target, SSA
work limit and image stack budget (`Driver.productionProfile`, with the plan's pins,
`Native.Plan.profile`). Its BIR frame-slot bound is `Driver.productionBIRSlots`, its tool invocations
are exactly those the tool pins name, in order (the first conjunct of `ToolPinsMatch`), and their roles
are exactly `roles`, the backend plan's handoff roles in order (`lcbRoles`, `llvmRoles`). Every one of
these is decided by the receipt alone. With the target, the SSA work limit and the image stack budget,
which the replay terms bind to the verifier's target and the project's selection (`ProjectMatches`),
they fix the whole profile (`ProductionProfile.iff`). Since each plan's roles are distinct, no two pins
share an invocation (`ProductionProfile.pins_unique`), so no two pins assign one invocation two digests.
-/
def ProductionProfile (roles : List ToolRole) (profile : ImageTheorem.Profile)
    (tools : List PinnedInvocation) : Prop :=
  profile.maxBIRSlots = Driver.productionBIRSlots ∧
  tools.map (·.invocation) = profile.tools ∧
  profile.tools.map (·.role) = roles

instance (roles : List ToolRole) (profile : ImageTheorem.Profile) (tools : List PinnedInvocation) :
    Decidable (ProductionProfile roles profile tools) :=
  inferInstanceAs (Decidable (_ ∧ _ ∧ _))

/-- **The profile is the production profile of its target, SSA work limit and image stack budget, with its
pins.** -/
theorem ProductionProfile.iff {roles : List ToolRole} {profile : ImageTheorem.Profile}
    {tools : List PinnedInvocation} :
    ProductionProfile roles profile tools ↔
      profile = ⟨profile.target, Driver.productionBIRSlots, profile.maxImageStackBytes,
        profile.maxSSAWork, tools.map (·.invocation)⟩ ∧
      (tools.map (·.invocation)).map (·.role) = roles := by
  obtain ⟨target, slots, stack, work, invocations⟩ := profile
  simp only [ProductionProfile, ImageTheorem.Profile.mk.injEq, true_and]
  constructor
  · rintro ⟨s, t, r⟩
    subst t
    exact ⟨⟨s, rfl⟩, r⟩
  · rintro ⟨⟨s, t⟩, r⟩
    subst t
    exact ⟨s, rfl, r⟩

theorem lcbRoles_nodup : lcbRoles.Nodup := by decide
theorem llvmRoles_nodup : llvmRoles.Nodup := by decide

/-- **No two pins share an invocation**: at a production profile whose roles are distinct, the
pins' invocations are distinct, so two pins naming one invocation are the same pin and no
invocation is pinned to two digests. -/
theorem ProductionProfile.pins_unique {roles : List ToolRole} {profile : ImageTheorem.Profile}
    {tools : List PinnedInvocation} (production : ProductionProfile roles profile tools)
    (distinct : roles.Nodup) :
    (tools.map (·.invocation)).Nodup ∧
      ∀ p ∈ tools, ∀ q ∈ tools, p.invocation = q.invocation → p = q := by
  have roles_eq : (tools.map (·.invocation)).map (·.role) = roles := by
    rw [production.2.1]; exact production.2.2
  have invocations : (tools.map (·.invocation)).Nodup := by
    rw [← roles_eq] at distinct
    exact List.Pairwise.of_map (·.role) (fun _ _ ne same => ne (same ▸ rfl)) distinct
  exact ⟨invocations, fun _ inP _ inQ same =>
    SSA.ZSTErasure.eq_of_map_nodup tools PinnedInvocation.invocation invocations inP inQ same⟩

/-- A list whose roles are distinct lists exactly one invocation of each of its roles. -/
private theorem filter_role_single :
    ∀ {tools : List ToolInvocation}, (tools.map (·.role)).Nodup →
      ∀ role ∈ tools.map (·.role), ∃ pin, tools.filter (·.role == role) = [pin]
  | [], _, _, mem => absurd mem List.not_mem_nil
  | a :: rest, nodup, role, mem => by
    rw [List.map_cons, List.nodup_cons] at nodup
    obtain ⟨fresh, distinct⟩ := nodup
    by_cases same : a.role = role
    · subst same
      refine ⟨a, ?_⟩
      rw [List.filter_cons_of_pos (by simp), List.filter_eq_nil_iff.mpr]
      intro b inRest equal
      exact fresh (by simpa using ⟨b, inRest, (beq_iff_eq.mp (by simpa using equal))⟩)
    · rw [List.filter_cons_of_neg (by simpa using same)]
      rcases List.mem_cons.mp mem with h | h
      · exact absurd h.symm same
      · exact filter_role_single distinct role h

/-- **Each handoff role is pinned once**: at a production profile whose roles are distinct, the
profile lists exactly one invocation of each role (`Profile.invocation`). -/
theorem ProductionProfile.invocations {roles : List ToolRole} {profile : ImageTheorem.Profile}
    {tools : List PinnedInvocation} (production : ProductionProfile roles profile tools)
    (distinct : roles.Nodup) : ∀ role ∈ roles, ∃ pin, profile.invocation role pin := by
  have roles_eq : profile.tools.map (·.role) = roles := production.2.2
  intro role mem
  rw [← roles_eq] at distinct mem
  exact filter_role_single distinct role mem

/-- **Each LCB handoff role is pinned once**: at a production LCB profile, the profile lists exactly
one invocation of each of the four roles `RegistryLCBHandoffs` reads (`Profile.invocation`). -/
theorem ProductionProfile.lcb_invocations {profile : ImageTheorem.Profile}
    {tools : List PinnedInvocation} (production : ProductionProfile lcbRoles profile tools) :
    ∀ role ∈ lcbRoles, ∃ pin, profile.invocation role pin :=
  production.invocations lcbRoles_nodup

/-- **Each LLVM handoff role is pinned once**: at a production LLVM profile, the profile lists
exactly one invocation of each of its three roles (`Profile.invocation`). -/
theorem ProductionProfile.llvm_invocations {profile : ImageTheorem.Profile}
    {tools : List PinnedInvocation} (production : ProductionProfile llvmRoles profile tools) :
    ∀ role ∈ llvmRoles, ∃ pin, profile.invocation role pin :=
  production.invocations llvmRoles_nodup

/-- **The tool pins' consistency is not left to the resolver**: at a production profile with its
pins, `ToolPinsMatch` is exactly that the context resolves each pin to bytes with the pinned digest;
its first conjunct holds. -/
theorem ToolPinsMatch.iff_pinned {roles : List ToolRole} {ctx : ReplayContext} {c : PreLinkCertificate}
    (production : ProductionProfile roles c.profile c.tools) :
    ToolPinsMatch ctx c ↔ ∀ pin ∈ c.tools, ∃ bytes, ctx.resolve pin.invocation = some bytes ∧
      Digest.sha .tool bytes = some pin.binary :=
  ⟨fun pins => pins.2, fun resolved => ⟨production.2.1, resolved⟩⟩

/-- IDs are global. Strictly backward references within the combined graph prove
acyclicity; upstream evidence can reference only other upstream nodes. -/
def OrderedGraph (graph : List EvidenceNode) : Prop :=
  (graph.map (·.id)).Nodup ∧ (graph.map (·.obligation)).Nodup ∧
  ∀ node ∈ graph, node.dependencies.Nodup ∧
    ∀ id ∈ node.dependencies, id < node.id ∧ ∃ previous ∈ graph, previous.id = id

/-- Resolve dependency names to the unique graph IDs. The exact prerequisite set is
part of the obligation, so a receipt cannot omit a dependency to survive revocation. -/
def HasDependencies (graph : List EvidenceNode) (goal : Obligation)
    (required : List Obligation) : Prop :=
  ∀ node ∈ graph, node.obligation = goal →
    ∀ prior ∈ graph, prior.id ∈ node.dependencies ↔ prior.obligation ∈ required

def Checked (read : Digest .evidence → Prop → Prop) (d : Digest .evidence) (p : Prop) : Prop :=
  p ∧ read d p

def HasEvidence (graph : List EvidenceNode) (goal : Obligation) (evidence : EdgeEvidence) : Prop :=
  ∃ node ∈ graph, node.obligation = goal ∧ node.evidence = evidence

/-- The graph has a node for `goal` whose evidence is `evidence d`, for a digest `d` checked against `p`. -/
def Replays (read : Digest .evidence → Prop → Prop) (graph : List EvidenceNode) (goal : Obligation)
    (evidence : Digest .evidence → EdgeEvidence) (p : Prop) : Prop :=
  ∃ d, HasEvidence graph goal (evidence d) ∧ Checked read d p

/-- Revocation is recursive in the graph, independently of the production status. -/
inductive StillAccepted (revoked : Obligation → Prop) (graph : List EvidenceNode) :
    Nat → Prop where
  | node {n : EvidenceNode} :
      n ∈ graph → ¬ revoked n.obligation →
      (∀ id ∈ n.dependencies, StillAccepted revoked graph id) → StillAccepted revoked graph n.id

def Fact.currentlyAccepted (fact : Fact) (revoked : Obligation → Prop)
    (graph : List EvidenceNode) : Prop :=
  (fact.productionStatus = .established ∨ fact.productionStatus = .conditional) ∧
  ∀ id ∈ fact.dependencies, StillAccepted revoked graph id

/-- The fact a node projects, if any: its judgment and production status, depending on the node
itself. -/
def EvidenceNode.fact (node : EvidenceNode) : Option Fact :=
  let fact judgment status := some ⟨judgment, status, [node.id]⟩
  match node.obligation with
  | .frontend => fact .sourceCorrespondence .established
  | .bir => fact .birCorrespondence .established
  | .llvmPrint => fact .llvmModuleCorrespondence .established
  | .lcbAdapter => fact .lcbAdapterCorrespondence .established
  | .lcbProfile => fact .lcbProfileValidation .established
  | .toolHandoffs => fact .buildHandoffs .conditional
  | .finalImage => fact .imageCorrespondence .conditional
  | .ssaPasses => fact .ssaPassCorrespondence .established
  | .external _ | .refusal => none

/-- The catalog is the projection of the validated obligations. Each fact depends on
its own node, so revocation also follows that node's transitive dependencies.

**Fact order** (obligation 4 of "Obligations for 7d.4", `docs/compiler/STAGE_INTERFACES.md`).
The checks project the facts of one list, the certificate's graph followed by the receipt's
(`GraphChecks`), so the facts follow the nodes in that order: the certificate's nodes first, each
graph in its list order, one fact per node that projects one (`factsFromEvidence_append`). -/
def factsFromEvidence (graph : List EvidenceNode) : List Fact :=
  graph.filterMap EvidenceNode.fact

/-- The facts of the certificate's graph followed by the receipt's are the certificate graph's
facts followed by the receipt graph's. -/
theorem factsFromEvidence_append (certificateGraph graph : List EvidenceNode) :
    factsFromEvidence (certificateGraph ++ graph) =
      factsFromEvidence certificateGraph ++ factsFromEvidence graph :=
  List.filterMap_append

/-! ## The SSA-pass node

A Slice 1 run's SSA-pass evidence is a payload (`Driver.Slice1.SSAPassPayload`) naming the
digests of the run's two SSA carriers and the work beside each, carried by a node with the
obligation `.ssaPasses` and the evidence `.ssaPass` (obligation 2 of "Obligations for 7d.4",
`docs/compiler/STAGE_INTERFACES.md`). The node is admitted only when its payload's fields are the
selected run's fields (`SSAPassAdmitted`). The rule is the same in the certificate's graph and in
the receipt's (`SSAPassAdmission`, applied to each by `ReceiptSSAPassAdmission`) at every boundary
that validates the facts projected from them: `RegistryReceiptChecks`, and the LCB and LLVM replay
terms of `Concrete.Evidence.Replay` with their soundness theorems. The selected run's fields are
computed only at a Slice 1 run (`ssaFieldsOf`, `none` at every other slice), so the node is refused
at the run of any other slice. An `ssaPassCorrespondence` fact means `Driver.Slice1.SSAPassExact`
between the selected run's SSA endpoints, which the admitted payload names: admission accepts only
the registered passes' endpoints (`registeredEndpoints`), and `ssaFieldsOf_names` relates them by
`Driver.Slice1.ssaPasses_exact` (`ssaPassCorrespondence_of_admitted` at every Slice 1 instance,
`ssaPassCorrespondence_of_fact` at the run the Slice 1 registration selects,
`SelectedReceiptChecks.ssaPassCorrespondence`). -/

section SSAPass

open Concrete.Interfaces ConcreteSpec.StageInterface

/-- The digest of an SSA carrier: of its canonical encoding (`Evidence.Carriers.ssaCanonical`), in
the `ssa` domain, by the kernel-evaluable route (`Digest.shaList`, which is `Digest.sha` of the
payload, `Digest.shaList_eq`). -/
def ssaDigest {slice : Slice} {profile : Interfaces.Profile} (ssa : SSA (sliceLoweringLanguage slice) profile) :
    Option (Digest .ssa) :=
  Digest.shaList .ssa (Evidence.Wire.Canonical.encode ssa)

/-- The fields of an SSA-pass payload: two carrier digests and the work beside each. -/
abbrev SSAFields := Option (Digest .ssa × Nat × Digest .ssa × Nat)

/-- **The registered SSA endpoints, decided**, at Slice 1's carrier types: whether the Slice 1
bundle's `buildSSA` (`Driver.Slice1.passes`) hands off `built` from the Memory carrier `memory` and
its SSA passes, the registered erasure, hand on `passed` from it. The carriers are compared by their
canonical encodings, which are injective (`Wire.Canonical.encode_injective`), and the work beside
each as a number (`registeredEndpoints_sound`). -/
def registeredSlice1Endpoints {profile : Interfaces.Profile} (memory : Memory (sliceLoweringLanguage sliceOne) profile)
    (built passed : SSA (sliceLoweringLanguage sliceOne) profile × Nat) : Bool :=
  match (registry (Driver.Slice1.passes profile)).buildSSA.run memory with
  | .ok b =>
    match (registry (Driver.Slice1.passes profile)).ssaPasses.run b with
    | .ok q =>
      decide (Evidence.Wire.Canonical.encode b.1 = Evidence.Wire.Canonical.encode built.1 ∧ b.2 = built.2 ∧
        Evidence.Wire.Canonical.encode q.1 = Evidence.Wire.Canonical.encode passed.1 ∧ q.2 = passed.2)
    | .error _ => false
  | .error _ => false

/-- **The registered SSA endpoints at a Slice 1 run** (`slice = sliceOne`):
`registeredSlice1Endpoints` at the run's carrier types. This is what binds an SSA-pass payload's
meaning to the registered passes whatever bundle a registry selects: the endpoints of another
bundle's run that differ from the registered passes' are not admitted (`ssaFieldsOf`). -/
def registeredEndpoints {profile : Interfaces.Profile} :
    {slice : Slice} → slice = sliceOne → Memory (sliceLoweringLanguage slice) profile →
      SSA (sliceLoweringLanguage slice) profile × Nat → SSA (sliceLoweringLanguage slice) profile × Nat → Bool
  | _, rfl, memory, built, passed => registeredSlice1Endpoints memory built passed

/-- **What the decision establishes**: endpoints `registeredEndpoints` accepts are what the Slice 1
bundle's `buildSSA` hands off from `memory` and what its SSA passes hand on from that. -/
theorem registeredEndpoints_sound {profile : Interfaces.Profile}
    {memory : Memory (sliceLoweringLanguage sliceOne) profile}
    {built passed : SSA (sliceLoweringLanguage sliceOne) profile × Nat}
    (registered : registeredEndpoints rfl memory built passed = true) :
    (registry (Driver.Slice1.passes profile)).buildSSA.run memory = .ok built ∧
      (registry (Driver.Slice1.passes profile)).ssaPasses.run built = .ok passed := by
  change registeredSlice1Endpoints memory built passed = true at registered
  unfold registeredSlice1Endpoints at registered
  cases ssaBuilt : (registry (Driver.Slice1.passes profile)).buildSSA.run memory with
  | error _ => rw [ssaBuilt] at registered; cases registered
  | ok b =>
    rw [ssaBuilt] at registered
    dsimp only at registered
    cases passedRan : (registry (Driver.Slice1.passes profile)).ssaPasses.run b with
    | error _ => rw [passedRan] at registered; cases registered
    | ok q =>
      rw [passedRan] at registered
      dsimp only at registered
      obtain ⟨sameBuilt, sameGiven, samePassed, sameLeft⟩ := of_decide_eq_true registered
      have hb : b = built := Prod.ext (Evidence.Wire.Canonical.encode_injective sameBuilt) sameGiven
      have hq : q = passed := Prod.ext (Evidence.Wire.Canonical.encode_injective samePassed) sameLeft
      subst hb hq
      exact ⟨rfl, passedRan⟩

/-- **The registered passes' own endpoints are accepted**: what the Slice 1 bundle's `buildSSA`
hands off from `memory` and what its SSA passes hand on from that. -/
theorem registeredEndpoints_of_run {profile : Interfaces.Profile}
    {memory : Memory (sliceLoweringLanguage sliceOne) profile}
    {built passed : SSA (sliceLoweringLanguage sliceOne) profile × Nat}
    (ssaBuilt : (registry (Driver.Slice1.passes profile)).buildSSA.run memory = .ok built)
    (passedRan : (registry (Driver.Slice1.passes profile)).ssaPasses.run built = .ok passed) :
    registeredEndpoints rfl memory built passed = true := by
  change registeredSlice1Endpoints memory built passed = true
  unfold registeredSlice1Endpoints
  rw [ssaBuilt]
  dsimp only
  rw [passedRan]
  exact decide_eq_true ⟨rfl, rfl, rfl, rfl⟩

/-- **The selected run's fields.** At a Slice 1 run with carriers `c` under the bundle `passes`:
`buildSSA` from the run's Memory carrier, the SSA passes from what it hands off, and, when those
endpoints are the registered passes' (`registeredEndpoints`), their fields
(`Driver.Slice1.runFields` under `ssaDigest`). At every other slice, where a stage fails, where the
bundle's endpoints are not the registered passes' and where a carrier has no digest, `none`. -/
def ssaFieldsOf {slice : Slice} {profile : Interfaces.Profile} (passes : Passes slice profile)
    (c : Driver.Carriers slice profile) : SSAFields :=
  if h : slice = sliceOne then
    match (registry passes).buildSSA.run c.memory with
    | .ok built =>
      match (registry passes).ssaPasses.run built with
      | .ok passed =>
        if registeredEndpoints h c.memory built passed then Driver.Slice1.runFields ssaDigest built passed
        else none
      | .error _ => none
    | .error _ => none
  else none

/-- Whether evidence is an SSA-pass payload. -/
def EdgeEvidence.isSSAPass : EdgeEvidence → Bool
  | .ssaPass _ => true
  | _ => false

/-- The payload of evidence `e` names the fields `fields`: `e` is an SSA-pass payload whose fields
are `fields`. -/
def PayloadAdmitted (fields : SSAFields) : EdgeEvidence → Prop
  | .ssaPass p => fields = some p.toFields
  | _ => False

instance (fields : SSAFields) (e : EdgeEvidence) : Decidable (PayloadAdmitted fields e) :=
  match e with
  | .ssaPass _ => inferInstanceAs (Decidable (_ = _))
  | .kernelChecked _ | .driverAttested | .openPremise _ | .compilerChecked _ => isFalse id

/-- **Admission of SSA-pass nodes in one graph**, against the selected run's fields `fields`: every
node whose obligation is the SSA passes or whose evidence is an SSA-pass payload has both, depends
on no node, and its payload's fields are `fields`. With `fields = none` (a run of another slice)
the graph has no such node. -/
def SSAPassAdmitted (fields : SSAFields) (graph : List EvidenceNode) : Prop :=
  ∀ node ∈ graph, (node.obligation = .ssaPasses ∨ node.evidence.isSSAPass = true) →
    node.obligation = .ssaPasses ∧ node.dependencies = [] ∧ PayloadAdmitted fields node.evidence

instance (fields : SSAFields) (graph : List EvidenceNode) : Decidable (SSAPassAdmitted fields graph) :=
  inferInstanceAs (Decidable (∀ node ∈ graph, _))

/-- **Admission at the selected run**: at every run of the selected instance `inst` at `p` on the
input (there is at most one), the graph's SSA-pass nodes are admitted against that run's fields. -/
def SSAPassAdmission {key : Driver.InstanceKey} (inst : Driver.ExecutableInstance key)
    (p : Driver.ProfileFor key.backend) (input : Stages.Input) (graph : List EvidenceNode) : Prop :=
  ∀ c, Driver.carriersFor inst p (input.stageSourceFor key.slice) = .ok c →
    SSAPassAdmitted (ssaFieldsOf (inst.passes p) c) graph

/-- At a run whose carriers are `c`, admission at the selected run is admission against `c`'s
fields. -/
theorem SSAPassAdmission.iff {key : Driver.InstanceKey} {inst : Driver.ExecutableInstance key}
    {p : Driver.ProfileFor key.backend} {input : Stages.Input} {graph : List EvidenceNode}
    {c : Driver.Carriers key.slice p.val}
    (ran : Driver.carriersFor inst p (input.stageSourceFor key.slice) = .ok c) :
    SSAPassAdmission inst p input graph ↔ SSAPassAdmitted (ssaFieldsOf (inst.passes p) c) graph :=
  ⟨fun admitted => admitted c ran, fun admitted c' ran' => by
    cases ran.symm.trans ran'
    exact admitted⟩

/-- An admitted SSA-pass node's payload names the fields. -/
theorem SSAPassAdmitted.payload {fields : SSAFields} {graph : List EvidenceNode}
    (admitted : SSAPassAdmitted fields graph) {node : EvidenceNode} (member : node ∈ graph)
    (obligation : node.obligation = .ssaPasses) :
    ∃ q, node.evidence = .ssaPass q ∧ fields = some q.toFields := by
  obtain ⟨-, -, payload⟩ := admitted node member (.inl obligation)
  revert payload
  cases node.evidence with
  | ssaPass q => exact fun names => ⟨q, rfl, names⟩
  | _ => exact False.elim

/-- **No SSA-pass node at a run of another slice**: a run outside Slice 1 has no fields, so a
graph admitted against it has no node with the SSA-pass obligation. -/
theorem ssaFieldsOf_other {slice : Slice} {profile : Interfaces.Profile} {passes : Passes slice profile}
    (c : Driver.Carriers slice profile) (other : slice ≠ sliceOne) : ssaFieldsOf passes c = none := by
  simp [ssaFieldsOf, other]

/-- A graph with no SSA-pass node (by obligation or by evidence) is admitted against every run's
fields: the rule constrains SSA-pass nodes only. -/
theorem SSAPassAdmitted.of_none {fields : SSAFields} {graph : List EvidenceNode}
    (no : ∀ node ∈ graph, node.obligation ≠ .ssaPasses ∧ node.evidence.isSSAPass = false) :
    SSAPassAdmitted fields graph := fun node member ssa =>
  (ssa.elim (no node member).1 fun evidence => Bool.false_ne_true ((no node member).2.symm.trans evidence)).elim

/-- **The fields of a Slice 1 run are its endpoints' fields**: where `ssaFieldsOf` gives fields at
a Slice 1 run of any bundle `passes`, the bundle's `buildSSA` hands off `built` from the run's Memory
carrier and its SSA passes hand on `passed` from it, these are the registered passes' endpoints
(`registeredEndpoints_sound`), so `Driver.Slice1.SSAPassExact` relates them
(`Driver.Slice1.ssaPasses_exact`), and every payload with those fields names them
(`SSAPassPayload.Names`). -/
theorem ssaFieldsOf_names {profile : Interfaces.Profile} {passes : Passes sliceOne profile}
    {c : Driver.Carriers sliceOne profile} {q : Driver.Slice1.SSAPassPayload (Digest .ssa)}
    (fields : ssaFieldsOf passes c = some q.toFields) :
    ∃ built passed, (registry passes).buildSSA.run c.memory = .ok built ∧
      (registry passes).ssaPasses.run built = .ok passed ∧ q.Names ssaDigest built passed ∧
      Driver.Slice1.SSAPassExact profile built passed := by
  simp only [ssaFieldsOf, dite_true] at fields
  split at fields
  · rename_i built ssaBuilt
    split at fields
    · rename_i passed passedRan
      split at fields
      · rename_i registered
        obtain ⟨registeredBuilt, registeredRan⟩ := registeredEndpoints_sound registered
        exact ⟨built, passed, ssaBuilt, passedRan, fields,
          Driver.Slice1.ssaPasses_exact profile registeredBuilt registeredRan⟩
      · cases fields
    · cases fields
  · cases fields

end SSAPass

/-- List dependencies of the checked final-image claim. An omitted intermediate
contract is bypassed by the final-image proof. Only the proved-stack claim
supplies the stack premise itself. -/
def ImageClaim.openPremises (path : LoweringPath) (claim : ImageClaim) : List ExternalPremise :=
  path.premises.filter fun p =>
    match (Premises.image p).use with
    | .notNeededForCheckedImage => false
    | .dischargedByStackProof .. => match claim with
      | .conditionalStack => true
      | .provedStack => false
    | .residual => true

def ImageBinding.openPremises (path : LoweringPath) : ImageBinding → List ExternalPremise
  | .driverAttested => path.premises
  | .imageValidated claim _ => claim.openPremises path

def ImageDependencies (path : LoweringPath) (binding : ImageBinding) : List Obligation :=
  (match binding with
   | .driverAttested => [.toolHandoffs]
   | .imageValidated .. => [.frontend]) ++ (binding.openPremises path).map Obligation.external

/-- The evidence the final-image node of a receipt with `binding` carries: driver attestation, or
the image-validated claim's evidence, which compiled code checked: `concrete build` makes the image's
checks when it writes the receipt (`NativeImage.Receipt.issue`). The kernel's check of the published
image is `concrete verify`'s (`Native.Verify.lcbImage`); it comes after the receipt, which does not
record it. -/
def ImageBinding.finalEvidence : ImageBinding → EdgeEvidence
  | .driverAttested => .driverAttested
  | .imageValidated _ d => .compilerChecked d

/-- Replay selects one of two fixed propositions. The checked claim supplies the
dependency list, which is never inferred from the receipt's declared premises.

The proposition is over the Slice 0 source semantics (`Slice0Source.Execution`, the semantics the
registered refinement `Slice0EndToEnd.registered_refines` is stated against) at the source project
and program: its trap observations name the structural diagnostic slot the compiler emits. The
image decodes, and the image's stack demand (the reference's `stackDemand`, determined from the
exact image bytes by the target's checker, not chosen by the claim) exists and is within the
profile's byte bound; some launch providing it is run-ready, and the image is correct for every
launch providing it. The source then observes something (`ImageClaim.sourceObserves`): the ready
launch's maximal refinement leaves the process neither stuck nor divergent, so it has a result,
which is a source observation. The proved-stack claim adds that every admitted launch provides it
(`ImageStackAdequate`). -/
def ImageClaim.proposition {Env : Type} {profile : Profile}
    {reference : TargetReference Env profile.target} (claim : ImageClaim)
    (n : NativeModels Env profile reference) (project : ConcreteSpec.Core.SourcePathSpan.Project)
    (program : ConcreteSpec.Surface0.Program) (exe : ByteArray) : Prop :=
  (∃ decoded, reference.decode exe = some decoded) ∧
  ∃ stack, reference.stackDemand exe = some stack ∧ stack ≤ profile.maxImageStackBytes ∧
    (∃ env, RunReadyAt n exe env stack) ∧
    ImageCorrect n ConcreteSpec.Slice0Source.Execution (project, program) exe stack ∧
    match claim with
    | .conditionalStack => True
    | .provedStack => ∀ env, n.launchAdmitted exe env → n.stackAdequate exe env stack

/-- The replayed proved-stack proposition establishes the catalog proposition of
`P_image_stack` (`ImageStackAdequate`) for the exact executable, at its demand. -/
theorem ImageClaim.checkedStackAdequate {Env : Type} {profile : Profile}
    {reference : TargetReference Env profile.target} {n : NativeModels Env profile reference}
    {project : ConcreteSpec.Core.SourcePathSpan.Project} {program : ConcreteSpec.Surface0.Program}
    {exe : ByteArray} {read : Digest .evidence → Prop → Prop} {digest : Digest .evidence}
    (checked : Checked read digest (ImageClaim.provedStack.proposition n project program exe)) :
    ImageStackAdequate n exe :=
  have ⟨_, stack, demand, bound, _, _, all⟩ := checked.1
  ⟨stack, demand, bound, all⟩

/-- **A maximal refinement into a source that never diverges gives a source observation.** The
target has an initial state; a finite target state with no result is not stuck, so it has a
successor, which is finite. Without a source observation no finite target state has a result (it
would be one), so these successors make a target run, which the refinement makes a source run. -/
theorem sourceObserves_of_maximal {A B E : Type} {s : ConcreteSpec.Transition.Semantics A E}
    {t : ConcreteSpec.Transition.Semantics B E} {a : A} {b : B}
    (maximal : Contracts.MaximalRefinement s t a b) (converges : ∀ run, ¬ s.diverges a run) :
    ∃ o, s.observes a o := by
  refine Classical.byContradiction fun silent => ?_
  have extend : ∀ q, t.finite b q → ∃ q', t.step b q q' ∧ t.finite b q' := by
    intro q finite
    refine Classical.byContradiction fun final => maximal.2.2 q ⟨finite, fun q' step => ?_, fun o result => ?_⟩
    · obtain ⟨start, initial, path⟩ := finite
      exact final ⟨q', step, start, initial, path.snoc step⟩
    · obtain ⟨p, pf, pr, -⟩ := maximal.1 q o finite result
      exact silent ⟨o, p, pf, pr⟩
  obtain ⟨q₀, initial⟩ := t.initialized b
  let next : {q // t.finite b q} → {q // t.finite b q} := fun q =>
    ⟨Classical.choose (extend q.1 q.2), (Classical.choose_spec (extend q.1 q.2)).2⟩
  let run : Nat → {q // t.finite b q} := fun i =>
    Nat.rec (motive := fun _ => {q // t.finite b q}) ⟨q₀, q₀, initial, .nil q₀⟩ (fun _ q => next q) i
  have stepping : ∀ i, t.step b (run i).1 (run (i + 1)).1 :=
    fun i => (Classical.choose_spec (extend (run i).1 (run i).2)).1
  obtain ⟨source, diverges, -⟩ := maximal.2.1 (fun i => (run i).1) ⟨initial, stepping⟩
  exact converges source diverges

/-- **A claim's source observes something**: the source never diverges
(`Slice0Source.not_diverges`), and a launch is run-ready at the image's demand, where the image is
correct (`sourceObserves_of_maximal`). -/
theorem ImageClaim.sourceObserves {Env : Type} {profile : Profile}
    {reference : TargetReference Env profile.target} {n : NativeModels Env profile reference}
    {claim : ImageClaim} {project : ConcreteSpec.Core.SourcePathSpan.Project}
    {program : ConcreteSpec.Surface0.Program} {exe : ByteArray}
    (holds : claim.proposition n project program exe) :
    ∃ o, ConcreteSpec.Slice0Source.Execution.observes (project, program) o :=
  have ⟨_, _, _, _, ⟨env, ready⟩, ⟨_, maximal, _⟩, _⟩ := holds
  sourceObserves_of_maximal (maximal env ready) (ConcreteSpec.Slice0Source.not_diverges _)

/-- **Registry-bound image replay.** The verifier's registry has a reference for the profile's
target, and the claim's proposition holds over that reference under the registered execution
policy, with any intermediate views (the proposition reads only the reference's process, decoder
and stack demand and the policy's judgments). -/
def ImageClaim.Replays (registry : NativeReferenceRegistry) (claim : ImageClaim) (profile : Profile)
    (project : ConcreteSpec.Core.SourcePathSpan.Project) (program : ConcreteSpec.Surface0.Program)
    (exe : ByteArray) : Prop :=
  ∃ r, registry profile.target = some r ∧
    ∀ views : NativeModels r.Env profile r.reference,
      claim.proposition (r.policy.models views) project program exe

/-- **Image transport.** A claim's proposition gives the source-to-image correspondence of the
composed theorem's image step (`Premises.SourceImageObservations`, the shape `Chain.SourceImage`
and `Premises.Slice0LCBImage` conclude): its readiness (`LaunchReady`, `RunReady`) is at the image's
stack demand, the demand the claim is stated at. The source safety comes from the source's
observation (`Slice0Source.safe_of_observation`), and its termination, which the liveness conjunct
needs, from the observation and the absence of source divergence (`Slice0Source.not_diverges`). -/
theorem ImageClaim.sourceImageObservations {Env : Type} {profile : Profile}
    {reference : TargetReference Env profile.target} {n : NativeModels Env profile reference}
    {claim : ImageClaim} {project : ConcreteSpec.Core.SourcePathSpan.Project}
    {program : ConcreteSpec.Surface0.Program} {exe : ByteArray}
    (holds : claim.proposition n project program exe) :
    Premises.SourceImageObservations n project program exe := by
  obtain ⟨o, observed⟩ := ImageClaim.sourceObserves holds
  obtain ⟨_, stack, demand, _, _, ⟨prefixes, maximal, live⟩, _⟩ := holds
  have launch : ∀ env, LaunchReady n exe env → LaunchReadyAt n exe env stack :=
    fun _ => (launchReady_iff demand).mp
  have run : ∀ env, RunReady n exe env → RunReadyAt n exe env stack :=
    fun _ => (runReady_iff demand).mp
  refine ⟨(ConcreteSpec.Slice0Source.safe_of_observation
      (ConcreteSpec.Slice0Source.observes_iff.mp observed)).1, ?_, ?_, ?_, ?_⟩
  · intro env ready q finite
    exact (prefixes env (launch env ready) q finite).1
  · intro env ready q o' finite result
    obtain ⟨p, pf, pr, -⟩ := (maximal env (run env ready)).1 q o' finite result
    exact ⟨p, pf, pr⟩
  · intro env ready r divergent
    obtain ⟨source, sd, -⟩ := (maximal env (run env ready)).2.1 r divergent
    exact ⟨source, sd⟩
  · intro _ env ready
    exact live ⟨⟨o, observed⟩, ConcreteSpec.Slice0Source.not_diverges _⟩ env (run env ready)

/-- A replayed claim transports through its registration. -/
theorem ImageClaim.Replays.sourceImageObservations {registry : NativeReferenceRegistry}
    {claim : ImageClaim} {profile : Profile} {project : ConcreteSpec.Core.SourcePathSpan.Project}
    {program : ConcreteSpec.Surface0.Program} {exe : ByteArray}
    (replays : claim.Replays registry profile project program exe) :
    ∃ r, registry profile.target = some r ∧ ∀ views : NativeModels r.Env profile r.reference,
      Premises.SourceImageObservations (r.policy.models views) project program exe :=
  have ⟨r, registered, holds⟩ := replays
  ⟨r, registered, fun views => ImageClaim.sourceImageObservations (holds views)⟩

/-! ## Validation at the registered evidence boundary

The receipt validation propositions indexed by the retired scalar run (`PreLinkValid`,
`RefusalValid`, `ImageReplay`, `ReceiptValid`) retired with it. These are the parts that
do not depend on that run, stated at the registered route's evidence boundary: the
handoff from the exact registered LCB output (`Premises.RegistryLCBHandoffs`), the linked
image of that build, the receipt's own evidence graph, and the receipt's and certificate's
envelopes against the replay context, the input and the registered output (`ReceiptEnvelope`,
`PreLinkEnvelope`), composed as `RegistryReceiptChecks` with the carriers bound to the
selected instance's run at the certificate's recorded profile (`InstanceRunAt`), the LLVM certificate's
envelope and run binding (`RegistryLLVMPreLinkChecks`), and refusal certificates against
the registered run's refusal at the recorded stage and profile (`RegistryRefusalChecks`). An
image-validated binding replays its claim through the verifier's reference registry over the
source program the registered frontend reads (`ImageBindingReplays`, which `ValidatedReceiptChecks`
adds to the receipt checks). What still needs the run's
values (frontend, BIR and backend correspondence evidence) stays with ISS-0157. -/

/-- Pre-link tool validation on the registered LCB route: the certificate's pins resolve in
the replay context to the digests it records, its link-input digests are the build's, and
the context's resolver attests every tool step of the handoff from the exact registered
output to the build. -/
def PreLinkToolsMatch (ctx : ReplayContext) (tools : NativeTools)
    (c : PreLinkCertificate) (output : Interfaces.LCBInput (Premises.RegistryLCBProfile c.profile))
    (build : Premises.RegistryLCBBuild) : Prop :=
  ToolPinsMatch ctx c ∧
  build.linkInputs.mapM (Digest.sha .linkInput) = some c.orderedLinkInputs ∧
  Premises.RegistryLCBHandoffs c.profile tools ctx.resolve output build

/-- The note a certificate determines for an image of `backend`: in the library's record format,
with the certificate's digest `certificate` (the receipt's, which `ReceiptEnvelope` checks against
the certificate's canonical encoding). -/
def ExpectedNote (c : PreLinkCertificate) (certificate : Digest .preLinkCertificate)
    (backend : Interfaces.BackendKind) : ExecutableNote :=
  ⟨Evidence.Records.format, certificate,
   c.identity.source, c.identity.compiler, c.identity.spec, c.bir,
   backend, c.profile.target, c.loweringPath⟩

/-- **Every expected note has a digest**: its canonical encoding is a fixed-size record (the format,
five 32-byte digests, `Evidence.Codecs.digest_tree_length`, and three enumerations), far inside
SHA-256's domain. -/
theorem ExpectedNote.defined (c : PreLinkCertificate) (certificate : Digest .preLinkCertificate)
    (backend : Interfaces.BackendKind) :
    Digest.Defined .executableNote (payload (ExpectedNote c certificate backend)) := by
  apply Digest.defined_of_size
  show (Evidence.Wire.Canonical.encode (ExpectedNote c certificate backend)).toArray.size < _
  rw [List.size_toArray, Evidence.Wire.Canonical.encode_eq]
  have := Evidence.Codecs.digest_tree_length certificate
  have := Evidence.Codecs.digest_tree_length c.identity.source
  have := Evidence.Codecs.digest_tree_length c.identity.compiler
  have := Evidence.Codecs.digest_tree_length c.identity.spec
  have := Evidence.Codecs.digest_tree_length c.bir
  have : (Evidence.Wire.Canonical.toTree backend).encode.length = 2 := by cases backend <;> rfl
  have : (Evidence.Wire.Canonical.toTree c.profile.target).encode.length = 2 := by
    cases c.profile.target <;> rfl
  have : (Evidence.Wire.Canonical.toTree c.loweringPath).encode.length = 2 := by
    cases c.loweringPath <;> rfl
  have : (Evidence.Wire.Canonical.toTree Evidence.Records.format).encode.length = 2 := rfl
  have : (Evidence.Wire.Codec.nat.encode 0).length = 1 := rfl
  have : (Evidence.Wire.Codec.nat.encode 2).length = 1 := rfl
  open Evidence.Wire in
  show (Tree.node 0 [Canonical.toTree Evidence.Records.format, Tree.node 0 [Canonical.toTree certificate,
    Tree.node 0 [Canonical.toTree c.identity.source, Tree.node 0 [Canonical.toTree c.identity.compiler,
    Tree.node 0 [Canonical.toTree c.identity.spec, Tree.node 0 [Canonical.toTree c.bir,
    Tree.node 0 [Canonical.toTree backend, Tree.node 0 [Canonical.toTree c.profile.target,
      Canonical.toTree c.loweringPath]]]]]]]]).encode.length < _
  simp only [Evidence.Wire.Tree.encode, Evidence.Wire.Tree.encodeAll, List.length_cons, List.length_append,
    List.length_nil, *]
  omega

/-- The digest of the expected note of `c` with certificate digest `certificate` for `backend`, as
the checked terms recompute it (`Digest.shaList`); every expected note has one
(`ExpectedNote.defined`). -/
def ExpectedNote.digest (c : PreLinkCertificate) (certificate : Digest .preLinkCertificate)
    (backend : Interfaces.BackendKind) : Digest .executableNote :=
  (Digest.shaList .executableNote (Evidence.Wire.Canonical.encode (ExpectedNote c certificate backend))).get
    (by rw [Digest.shaList_eq]; exact ExpectedNote.defined c certificate backend)

theorem ExpectedNote.shaList_digest (c : PreLinkCertificate) (certificate : Digest .preLinkCertificate)
    (backend : Interfaces.BackendKind) :
    Digest.shaList .executableNote (Evidence.Wire.Canonical.encode (ExpectedNote c certificate backend)) =
      some (ExpectedNote.digest c certificate backend) :=
  (Option.some_get _).symm

/-- The expected note's digest is the recorded note `NoteDigest` accepts. -/
theorem ExpectedNote.noteDigest (c : PreLinkCertificate) (certificate : Digest .preLinkCertificate)
    (backend : Interfaces.BackendKind) :
    Digest.sha .executableNote (payload (ExpectedNote c certificate backend)) =
      some (ExpectedNote.digest c certificate backend) :=
  (Digest.shaList_eq _ _).symm.trans (ExpectedNote.shaList_digest c certificate backend)

/-- Parse the actual note and validate insertion after link. Insertion must leave the
loaded image unchanged, including entry state and relocations. The link inputs and
pre-link digest precede insertion, so the note cannot depend on itself. -/
structure NoteFormat where
  read : ByteArray → Option ByteArray → Prop
  insertNonLoaded : ByteArray → ByteArray → ByteArray → Prop

/-- The recorded note digest, if any, is the digest of the certificate's expected note: a fact
of the record alone, which replay recomputes (`Evidence.Replay.NoteDigestChecks`). -/
def NoteDigest (c : PreLinkCertificate) (certificate : Digest .preLinkCertificate) (backend : Interfaces.BackendKind) :
    Option (Digest .executableNote) → Prop
  | none => True
  | some d => Digest.sha .executableNote (payload (ExpectedNote c certificate backend)) = some d

/-- The note's placement in the published executable: with no note, the executable is the exact
linked image (`RegistryLCBBuild.image`) and reads as having none; with a note, the executable reads
as carrying the expected note's bytes, inserted into the linked image without changing what loads.
A fact of the native files, which replay does not read. -/
def NotePlaced (format : NoteFormat) (c : PreLinkCertificate) (certificate : Digest .preLinkCertificate)
    (backend : Interfaces.BackendKind) (linked exe : ByteArray) : Option (Digest .executableNote) → Prop
  | none => exe = linked ∧ format.read exe none
  | some _ =>
    let bytes := payload (ExpectedNote c certificate backend)
    format.read exe (some bytes) ∧ format.insertNonLoaded linked bytes exe

/-- The note, if any, is the certificate's expected note (`NoteDigest`) inserted into the exact
linked image to give the published executable (`NotePlaced`). -/
def NoteMatches (format : NoteFormat) (c : PreLinkCertificate) (certificate : Digest .preLinkCertificate)
    (backend : Interfaces.BackendKind) (linked exe : ByteArray) (digest : Option (Digest .executableNote)) : Prop :=
  NoteDigest c certificate backend digest ∧ NotePlaced format c certificate backend linked exe digest

/-- Note insertion preserves decoding, the stack demand, launch admission independently of stack
adequacy, and the verifier's readiness and behavior guarantees, from the linked image to
the published executable. Both images have the same stack demand, and have one: an image without a
demand has no ready launch (`LaunchReady`), so without it the readiness-guarded guarantees would
hold vacuously. -/
structure ImagePreserved {Env : Type} {profile : Profile}
    {platform : TargetReference Env profile.target} (n : NativeModels Env profile platform)
    (linked exe : ByteArray) : Prop where
  decoding : platform.decode exe = platform.decode linked
  demand : ∃ stack, platform.stackDemand linked = some stack ∧ platform.stackDemand exe = some stack
  admission : ∀ env, n.launchAdmitted linked env ↔ n.launchAdmitted exe env
  launchReady : ∀ env, LaunchReady n linked env ↔ LaunchReady n exe env
  runReady : ∀ env, RunReady n linked env ↔ RunReady n exe env
  prefixes : ∀ env, LaunchReady n exe env →
    Contracts.PrefixSafety n.process n.process (linked, env) (exe, env)
  maximal : ∀ env, RunReady n exe env →
    Contracts.MaximalRefinement n.process n.process (linked, env) (exe, env) ∧
    ((∃ o, n.process.observes (linked, env) o) →
      ∃ o, n.process.observes (exe, env) o)

/-- Replay of a driver-attested image: the models follow the verifier's policy and the
published bytes preserve the linked image. The image-validated binding instead replays its
claim over the source program through the reference registry (`ImageBindingReplays`). -/
def DriverAttestedReplay {Env : Type} {profile : Profile}
    {platform : TargetReference Env profile.target} (policy : ExecutionPolicy Env)
    (n : NativeModels Env profile platform) (linked exe : ByteArray) : Prop :=
  policy.Anchors n ∧ ImagePreserved n linked exe

/-- The evidence-graph validation of a receipt with certificate graph `certificateGraph`, receipt
graph `graph`, facts `facts`, open premises `openPremises` and image binding `binding` on lowering
path `path`: one acyclic graph over the certificate and receipt nodes, facts projected from it in
its order (`factsFromEvidence`: the certificate's nodes, then the receipt's), the binding's open
premises each with exactly one open-premise node, every receipt node the final image, an SSA-pass
node or an open premise, and the final image depending on exactly the obligations its binding
requires. An SSA-pass node's payload is checked against the selected run by `SSAPassAdmission`,
in either graph, at the boundaries that select the run. -/
def GraphChecks (certificateGraph graph : List EvidenceNode) (facts : List Fact)
    (openPremises : List ExternalPremise) (binding : ImageBinding) (path : LoweringPath) : Prop :=
  OrderedGraph (certificateGraph ++ graph) ∧
  facts = factsFromEvidence (certificateGraph ++ graph) ∧
  openPremises = binding.openPremises path ∧
  (∀ p, p ∈ openPremises ↔ HasEvidence graph (.external p) (.openPremise p.name)) ∧
  (∀ node ∈ graph, node.obligation = .finalImage ∨ node.obligation = .ssaPasses ∨
    ∃ p ∈ openPremises, node.obligation = .external p) ∧
  (∀ p, HasDependencies (certificateGraph ++ graph) (.external p) []) ∧
  HasDependencies (certificateGraph ++ graph) .finalImage (ImageDependencies path binding) ∧
  HasEvidence graph .finalImage binding.finalEvidence

/-- The receipt's evidence-graph validation (`GraphChecks` of its graphs, facts, open premises,
binding and its certificate's lowering path). -/
def ReceiptGraphChecks (r : Receipt) : Prop :=
  GraphChecks r.certificate.evidenceGraph r.evidenceGraph r.facts r.openPremises r.binding
    r.certificate.loweringPath

instance OrderedGraph.decidable (graph : List EvidenceNode) : Decidable (OrderedGraph graph) :=
  inferInstanceAs (Decidable (_ ∧ _ ∧ _))

instance HasDependencies.decidable (graph : List EvidenceNode) (goal : Obligation)
    (required : List Obligation) : Decidable (HasDependencies graph goal required) :=
  inferInstanceAs (Decidable (∀ node ∈ graph, _))

instance HasEvidence.decidable (graph : List EvidenceNode) (goal : Obligation)
    (evidence : EdgeEvidence) : Decidable (HasEvidence graph goal evidence) :=
  inferInstanceAs (Decidable (∃ node ∈ graph, _))

/-- Every external premise is in the catalog's enumeration (`Premises.external`). -/
theorem mem_external (p : ExternalPremise) : p ∈ Premises.external := by
  cases p <;> decide

/-- **The graph checks are decided**: the two quantifiers over external premises range over the
catalog's enumeration (`mem_external`), and every other quantifier is bounded by a graph or a list.
`Replay.check` evaluates this instance in the kernel. -/
instance GraphChecks.decidable (certificateGraph graph : List EvidenceNode) (facts : List Fact)
    (openPremises : List ExternalPremise) (binding : ImageBinding) (path : LoweringPath) :
    Decidable (GraphChecks certificateGraph graph facts openPremises binding path) :=
  decidable_of_iff (OrderedGraph (certificateGraph ++ graph) ∧
      facts = factsFromEvidence (certificateGraph ++ graph) ∧
      openPremises = binding.openPremises path ∧
      (∀ p ∈ Premises.external,
        (p ∈ openPremises ↔ HasEvidence graph (.external p) (.openPremise p.name))) ∧
      (∀ node ∈ graph, node.obligation = .finalImage ∨ node.obligation = .ssaPasses ∨
        ∃ p ∈ openPremises, node.obligation = .external p) ∧
      (∀ p ∈ Premises.external, HasDependencies (certificateGraph ++ graph) (.external p) []) ∧
      HasDependencies (certificateGraph ++ graph) .finalImage (ImageDependencies path binding) ∧
      HasEvidence graph .finalImage binding.finalEvidence)
    ⟨fun ⟨a, b, c, d, e, f, g, h⟩ => ⟨a, b, c, fun p => d p (mem_external p), e,
        fun p => f p (mem_external p), g, h⟩,
      fun ⟨a, b, c, d, e, f, g, h⟩ => ⟨a, b, c, fun p _ => d p, e, fun p _ => f p, g, h⟩⟩

instance ReceiptGraphChecks.decidable (r : Receipt) : Decidable (ReceiptGraphChecks r) :=
  inferInstanceAs (Decidable (GraphChecks _ _ _ _ _ _))

/-- The certificate's build identity is the replayed source's and the context's compiler and
spec: source digest and path of the loaded input, compiler and spec digests. -/
def IdentityMatches (ctx : ReplayContext)
    (input : Stages.Input) (identity : BuildIdentity) : Prop :=
  Digest.sha .source input.source = some identity.source ∧ identity.sourcePath = input.path ∧
  Digest.sha .compiler ctx.compiler = some identity.compiler ∧
  Digest.sha .spec ctx.spec = some identity.spec

/-- The replayed project's selection: its root manifest's bytes (`none` in single-file mode)
resolved by the compiler's own boundary (`Driver.Project.resolve`, the function `concrete build`
runs before compilation), giving the manifest's identity, the selected language-rules version,
the effective SSA work limit (`Driver.ssaWorkOf`), and the effective image stack budget
(`Driver.imageStackBytesOf`); none if the boundary refuses the manifest, for instance for a missing
or unsupported pin. -/
def manifestSelection (manifest : Option ByteArray) :
    Option (Driver.Project.ManifestIdentity × ConcreteSpec.Project.LanguageRulesVersion × Nat × Nat) :=
  (Driver.Project.resolve manifest).toOption.map fun r =>
    (r.identity, r.version, Driver.ssaWorkOf r.settings, Driver.imageStackBytesOf r.settings)

/-- A recorded manifest identity, language-rules version, SSA work limit and image stack budget are
the replayed project's. A certificate recording another manifest, version or limit is refused even
when the program would compile under both (docs/decisions.md#amendment-2026-12-06-stack-budget). -/
def ProjectMatches (manifest : Option ByteArray) (identity : Driver.Project.ManifestIdentity)
    (version : ConcreteSpec.Project.LanguageRulesVersion) (ssaWork : Nat)
    (imageStackBytes : Nat) : Prop :=
  manifestSelection manifest = some (identity, version, ssaWork, imageStackBytes)

instance (manifest : Option ByteArray) (identity : Driver.Project.ManifestIdentity)
    (version : ConcreteSpec.Project.LanguageRulesVersion) (ssaWork imageStackBytes : Nat) :
    Decidable (ProjectMatches manifest identity version ssaWork imageStackBytes) :=
  inferInstanceAs (Decidable (_ = _))

/-- Single-file mode records the absent manifest, the supported version, the default SSA work
limit, and the default 8 MiB image stack budget. -/
theorem projectMatches_standalone :
    ProjectMatches none .absent ConcreteSpec.Project.supportedLanguage Driver.productionSSAWork
      Driver.productionImageStackBytes := rfl

/-- A project that selects `identity`, `version`, `limit` and `stackLimit` binds no other recorded
quadruple. -/
theorem ProjectMatches.ne {manifest : Option ByteArray}
    {identity recordedIdentity : Driver.Project.ManifestIdentity}
    {version recordedVersion : ConcreteSpec.Project.LanguageRulesVersion}
    {limit recorded stackLimit recordedStack : Nat}
    (resolved : ProjectMatches manifest identity version limit stackLimit)
    (differs : (identity, version, limit, stackLimit) ≠
      (recordedIdentity, recordedVersion, recorded, recordedStack)) :
    ¬ ProjectMatches manifest recordedIdentity recordedVersion recorded recordedStack := fun h =>
  differs (Option.some.inj (resolved.symm.trans h))

/-- A manifest the boundary refuses binds no recorded identity, version, SSA limit or stack budget. -/
theorem ProjectMatches.refused {manifest : Option ByteArray}
    {identity : Driver.Project.ManifestIdentity}
    {version : ConcreteSpec.Project.LanguageRulesVersion} {ssaWork imageStackBytes : Nat}
    (refused : manifestSelection manifest = none) :
    ¬ ProjectMatches manifest identity version ssaWork imageStackBytes := by
  intro h
  unfold ProjectMatches at h
  rw [refused] at h
  cases h

/-- The certificate's LCB inputs are those of the exact registered output and its build: the
pinned revision and compiler identity, the digests of the output's LCB source function, its
LCB job (`LCBJob.lcbFunctionJob`) and its trap table, each by its canonical encoding
(`Wire.Canonical.payload`), its runtime input, and the build's assemblies and objects. The
checked adapter and profile evidence stay with ISS-0157. -/
def RegistryInputsMatch {profile : Interfaces.Profile} (inputs : BackendInputs)
    (output : Interfaces.LCBInput profile) (build : Premises.RegistryLCBBuild) : Prop :=
  match inputs with
  | .lcb i =>
    i.revision = build.revision ∧ i.compilerIdentity = build.compilerIdentity ∧
    Digest.sha .lcbFunction (payload output.body) = some i.function ∧
    Digest.sha .lcbJob (payload (Backend.LCBJob.lcbFunctionJob output.body)) = some i.job ∧
    Digest.sha .siteTable (payload output.sites) = some i.siteTable ∧
    Digest.sha .runtimeInput output.runtimeInput = some i.runtimeInput ∧
    Digest.sha .assembly build.bodyAssembly = some i.bodyAssembly ∧
    Digest.sha .assembly build.runtimeAssembly = some i.runtimeAssembly ∧
    Digest.sha .objectFile build.bodyObject = some i.bodyObject ∧
    Digest.sha .objectFile build.runtimeObject = some i.runtimeObject
  | .llvm _ => False

/-- The registered run whose carriers a certificate records: the run of the instance the certificate's
claim selects (`Driver.selectClaim`), at a full profile of its backend, on the input's stage source for
the key's slice, succeeded with exactly the BIR carrier `bir` and the backend output `output`. For Slice
0 this is the checked route of the production bundle, the route `concrete build` runs (`Driver.build`).
A check states it at the profile its certificate records (`Premises.RegistryLCBProfile`,
`Premises.RegistryLLVMProfile`), and what that binds differs by field:

* The backend and target select the run's emitter, so the carriers are those of that target.
* The SSA work limit is an upper bound the run enforces, and `ProjectMatches` binds the recorded
  value exactly to the replayed project's.
* The BIR slot bound is a lower bound by design: the run refuses a program whose frame exceeds it
  (`Driver.TargetStage.birSlots`), so a recorded bound below the frame has no carriers, but a
  certificate recording any bound the program still fits describes the same run and passes these
  registry checks. The replay terms (`Replay.Checks`, `Replay.LLVMChecks`) bind it exactly to
  `Driver.productionBIRSlots` (`ProductionProfile`).
* The image stack budget is the project's `[policy] max-stack-bytes`, or the 8 MiB default
  (`Driver.imageStackBytesOf`), which `ProjectMatches` binds exactly. No pass reads it; the image claim
  compares the image's demand with it (docs/decisions.md, ruling of 2026-12-11 on an image's stack demand,
  item 3). -/
def InstanceRunAt {key : Driver.InstanceKey} (inst : Driver.ExecutableInstance key)
    (p : Driver.ProfileFor key.backend) (input : Stages.Input)
    (bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage key.slice) p.val)
    (output : Interfaces.BackendOutput p.val) : Prop :=
  ∃ c, Driver.carriersFor inst p (input.stageSourceFor key.slice) = .ok c ∧
    c.bir = bir ∧ c.output = output

/-- One instance run binds one BIR carrier and one output: a certificate recording another
carrier or output for the same instance, profile and input is rejected. -/
theorem InstanceRunAt.unique {key : Driver.InstanceKey} {inst : Driver.ExecutableInstance key}
    {p : Driver.ProfileFor key.backend} {input : Stages.Input}
    {bir bir' : Interfaces.BIR (Interfaces.sliceLoweringLanguage key.slice) p.val}
    {output output' : Interfaces.BackendOutput p.val}
    (run : InstanceRunAt inst p input bir output) (run' : InstanceRunAt inst p input bir' output') :
    bir = bir' ∧ output = output' := by
  obtain ⟨c, ran, rfl, rfl⟩ := run
  obtain ⟨c', ran', rfl, rfl⟩ := run'
  cases ran.symm.trans ran'
  exact ⟨rfl, rfl⟩

/-- The pre-link certificate's envelope at the registered LCB run: its claim's format (the
library's record format), its build
identity against the input and the context, its LCB lowering path for the profile's target, its
BIR digest against the run's BIR carrier, and its LCB inputs against the run's output and the
build. -/
def PreLinkEnvelope {slice : ConcreteSpec.StageInterface.Slice} {profile : Interfaces.Profile}
    (ctx : ReplayContext) (input : Stages.Input) (c : PreLinkCertificate)
    (bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice) profile)
    (output : Interfaces.LCBInput profile) (build : Premises.RegistryLCBBuild) : Prop :=
  c.claim.format = Evidence.Records.format ∧ IdentityMatches ctx input c.identity ∧
  c.loweringPath = lcbPath c.profile.target ∧ Digest.sha .bir (payload bir) = some c.bir ∧
  RegistryInputsMatch c.inputs output build

/-- The certificate's LLVM inputs are those of the exact registered LLVM output and its build:
the digests of the two module byte arrays `concrete build` writes for the output
(`LLVMInput.bytesAt`) and of the build's two objects. The checked print correspondence
evidence stays with ISS-0157. -/
def RegistryLLVMInputsMatch {profile : Interfaces.Profile} (inputs : BackendInputs)
    (output : Interfaces.LLVMInput profile) (build : Premises.RegistryLLVMBuild) : Prop :=
  match inputs with
  | .llvm i =>
    Digest.sha .llvmModule (output.bytesAt .component) = some i.componentModule ∧
    Digest.sha .llvmModule (output.bytesAt .launcher) = some i.launcherModule ∧
    Digest.sha .objectFile build.componentObject = some i.componentObject ∧
    Digest.sha .objectFile build.launcherObject = some i.launcherObject
  | .lcb _ => False

/-- Pre-link validation of an LLVM certificate at the registered LLVM run, independent of the
LLVM tool handoff (no registered LLVM handoff proposition exists, ISS-0157): its claim's format,
its build identity against the input and the context, the LLVM lowering path, its BIR digest
against the run's BIR carrier, its LLVM inputs against the run's output and the build
(`RegistryLLVMInputsMatch`), its tool pins against the context (`ToolPinsMatch`), its
link-input digests against the build's, and the BIR carrier and output being those of the
selected instance's run at the LLVM profile the certificate's recorded profile selects
(`InstanceRunAt`; `PreLinkValid`'s `BIRSlotsFit c.profile out.bir`). The module digests are of
the bytes rendered at that profile, whose header names its target (`LLVMInput.bytesAt`). The
run's SSA work limit and image stack budget are those of the certificate's recorded profile, which with
its recorded manifest identity and language-rules version must be the replayed project's `manifest`
selection (`ProjectMatches`). The certificate's recorded claim is the selection's. The codec is
the selection's (`Driver.selectClaim`, `SelectedLLVMPreLinkChecks`). -/
def RegistryLLVMPreLinkChecks {slice : ConcreteSpec.StageInterface.Slice} {route : Interfaces.Route}
    (ctx : ReplayContext) (input : Stages.Input) (manifest : Option ByteArray) (c : PreLinkCertificate)
    (sel : ClaimSelection ⟨slice, .llvm, route⟩ ⟨Premises.RegistryLLVMProfile c.profile, rfl⟩)
    (bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice)
      (Premises.RegistryLLVMProfile c.profile))
    (output : Interfaces.LLVMInput (Premises.RegistryLLVMProfile c.profile))
    (build : Premises.RegistryLLVMBuild) : Prop :=
  c.claim.format = Evidence.Records.format ∧ IdentityMatches ctx input c.identity ∧
  c.loweringPath = .llvm ∧ Digest.sha .bir (payload bir) = some c.bir ∧
  RegistryLLVMInputsMatch c.inputs output build ∧
  ToolPinsMatch ctx c ∧
  build.linkInputs.mapM (Digest.sha .linkInput) = some c.orderedLinkInputs ∧
  InstanceRunAt sel.inst sel.profile input bir output ∧
  ProjectMatches manifest c.identity.manifest c.identity.languageRules c.profile.maxSSAWork
    c.profile.maxImageStackBytes ∧
  c.claim = sel.claim

/-- LLVM pre-link replay at the shared selection: the certificate's recorded claim and the LLVM
profile its recorded profile selects choose the instance and the codec from the registration
(`Driver.selectClaim`), and the certificate passes the checks at that selection. -/
def SelectedLLVMPreLinkChecks (registry : ClaimRegistry) {slice : ConcreteSpec.StageInterface.Slice}
    (route : Interfaces.Route) (ctx : ReplayContext) (input : Stages.Input) (manifest : Option ByteArray)
    (c : PreLinkCertificate)
    (bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice)
      (Premises.RegistryLLVMProfile c.profile))
    (output : Interfaces.LLVMInput (Premises.RegistryLLVMProfile c.profile))
    (build : Premises.RegistryLLVMBuild) : Prop :=
  ∃ sel, Driver.selectClaim registry ⟨slice, .llvm, route⟩ ⟨Premises.RegistryLLVMProfile c.profile, rfl⟩
      c.claim = .ok sel ∧
    RegistryLLVMPreLinkChecks ctx input manifest c sel bir output build

/-- The replay of a refusal at its recorded stage, in the order `concrete build` makes its checks
(`Concrete.Driver.BuildRefusal`, header), so an earlier check's refusal is no later stage's. A `shared`
refusal is the source stage refusing (`Driver.sourceStage`: the source limits, then the source phase). A
target-phase refusal at `profile` and `stage` is the source stage succeeding and the target phase, run at
exactly `profile` (`Driver.production profile`), failing at `stage` (`Driver.stagedAfterAdmission`) with a
failure whose CLI refusal on the profile's backend is the refusal. A stack-policy refusal is the source stage
and the target phase succeeding at `profile`, the output's assembly succeeding (`Driver.assemblyRefusal`),
and the stack policy (`Driver.stackPolicyRefusal`) refusing, under the project manifest, the linked image
`image`, whose digest is the recorded one. That the build's native jobs succeed and link `image` from that
output is not replayed: no term here runs them. -/
def RegistryRefusalAt (input : Stages.Input) (manifest image : Option ByteArray) :
    RefusalStage → Refusal → Prop
  | .shared, refusal => Driver.sourceStage input = .error refusal
  | .target profile stage, refusal => ∃ admitted failure,
    Driver.sourceStage input = .ok admitted ∧
    Driver.stagedAfterAdmission (Driver.production profile) admitted = .error (stage, failure) ∧
    failure.toRefusal profile.backend = refusal
  | .stack profile digest, refusal => (∃ admitted output,
      Driver.sourceStage input = .ok admitted ∧
      Driver.stagedAfterAdmission (Driver.production profile) admitted = .ok output ∧
      Driver.assemblyRefusal output = none) ∧
    image.map (Digest.sha .executable) = digest.map some ∧
    Driver.stackPolicyRefusal manifest profile.backendTarget profile.backend image = some refusal

/-- **What `concrete build` of one backend refuses**, at the effective SSA work limit `ssaWork` and image
stack budget `imageStack`: what it refuses before the stack policy (`Driver.buildRefusal`), or, when that is
nothing, the stack policy's refusal of the linked image `image` under the project manifest (`none`: before
any native job). A failure of a native job is a tool failure and not among these. -/
def BuildRefuses (input : Stages.Input) (manifest image : Option ByteArray)
    (backend : Interfaces.BackendKind) (target : Backend.LCB.Target) (ssaWork imageStack : Nat)
    (refusal : Refusal) : Prop :=
  Driver.buildRefusal backend target ssaWork imageStack input = some refusal ∨
    Driver.buildRefusal backend target ssaWork imageStack input = none ∧
      Driver.stackPolicyRefusal manifest target backend image = some refusal

/-- The stages `concrete build --backend backend` on `target` at the effective SSA work limit `ssaWork`
and image stack budget `imageStack` can record: the source stage, or a target-phase stage or the stack
policy at the production profile of these. -/
def RefusalStage.Selects (backend : Interfaces.BackendKind) (target : Backend.LCB.Target)
    (ssaWork imageStack : Nat) : RefusalStage → Prop
  | .shared => True
  | .target profile _ | .stack profile _ =>
    profile = Driver.productionProfile backend target ssaWork imageStack

/-- A replayed refusal at a stage `concrete build` selects is that build's refusal. -/
theorem RegistryRefusalAt.build {input : Stages.Input} {manifest image : Option ByteArray}
    {stage : RefusalStage} {refusal : Refusal}
    {backend : Interfaces.BackendKind} {target : Backend.LCB.Target} {ssaWork imageStack : Nat}
    (replayed : RegistryRefusalAt input manifest image stage refusal)
    (selected : stage.Selects backend target ssaWork imageStack) :
    BuildRefuses input manifest image backend target ssaWork imageStack refusal := by
  unfold BuildRefuses
  rw [Driver.buildRefusal_eq_stages]
  cases stage with
  | shared =>
    change Driver.sourceStage input = .error refusal at replayed
    rw [replayed]
    exact .inl rfl
  | target profile stage =>
    cases selected
    obtain ⟨admitted, failure, source, staged, rendered⟩ := replayed
    rw [source]
    dsimp only
    unfold Driver.targetOutcome
    rw [staged]
    exact .inl (congrArg some rendered)
  | stack profile digest =>
    cases selected
    obtain ⟨⟨admitted, output, source, staged, assembled⟩, -, refused⟩ := replayed
    rw [source]
    dsimp only
    unfold Driver.targetOutcome
    rw [staged]
    exact .inr ⟨assembled, refused⟩

/-- **Every refusal `concrete build` makes before the assembly replays at a stage that build selects**: one
of the source limits, or one of the registered chain when there is none. A refusal of the assembly
(`Driver.assemblyRefusal`) has no stage, so no certificate records it. -/
theorem RegistryRefusalAt.of_build {input : Stages.Input} {manifest image : Option ByteArray}
    {refusal : Refusal} {backend : Interfaces.BackendKind} {target : Backend.LCB.Target}
    {ssaWork imageStack : Nat}
    (refused : Driver.earlyRefusal input = some refusal ∨ Driver.earlyRefusal input = none ∧
      Driver.build backend target ssaWork imageStack input.stageSource = .error refusal) :
    ∃ stage, stage.Selects backend target ssaWork imageStack ∧
      RegistryRefusalAt input manifest image stage refusal := by
  obtain early | ⟨early, refused⟩ := refused
  · refine ⟨.shared, trivial, ?_⟩
    change Driver.sourceStage input = _
    rw [Driver.sourceStage, early]
  have stage_eq : Driver.sourceStage input = Driver.sourcePhase input.stageSource := by
    rw [Driver.sourceStage, early]
  rw [Driver.build_eq_phases] at refused
  cases source : Driver.sourcePhase input.stageSource with
  | error r =>
    rw [source] at refused; cases refused
    exact ⟨.shared, trivial, stage_eq.trans source⟩
  | ok admitted =>
    rw [source] at refused
    change (Driver.afterAdmission (Driver.production (Driver.productionProfile backend target ssaWork
      imageStack)) admitted).mapError (Driver.Failure.toRefusal backend) = _ at refused
    cases after : Driver.afterAdmission (Driver.production (Driver.productionProfile backend target ssaWork
        imageStack)) admitted with
    | ok _ => rw [after] at refused; cases refused
    | error failure =>
      rw [after] at refused; cases refused
      obtain ⟨stage, staged⟩ := Driver.afterAdmission_error_staged after
      exact ⟨.target (Driver.productionProfile backend target ssaWork imageStack) stage,
        rfl, admitted, failure, stage_eq.trans source, staged, rfl⟩

/-- **Every stack-policy refusal of `concrete build` replays at a stage that build selects**: one of a build
that refuses nothing earlier, when the image it refused, if there is one, is within SHA-256's domain. -/
theorem RegistryRefusalAt.of_stack {input : Stages.Input} {manifest image : Option ByteArray}
    {refusal : Refusal} {backend : Interfaces.BackendKind} {target : Backend.LCB.Target}
    {ssaWork imageStack : Nat} {digest : Option (Digest .executable)}
    (hashed : image.map (Digest.sha .executable) = digest.map some)
    (built : Driver.buildRefusal backend target ssaWork imageStack input = none)
    (refused : Driver.stackPolicyRefusal manifest target backend image = some refusal) :
    ∃ stage, stage.Selects backend target ssaWork imageStack ∧
      RegistryRefusalAt input manifest image stage refusal := by
  refine ⟨.stack (Driver.productionProfile backend target ssaWork imageStack) digest, rfl, ?_, hashed, refused⟩
  rw [Driver.buildRefusal_eq_stages] at built
  cases source : Driver.sourceStage input with
  | error r => rw [source] at built; cases built
  | ok admitted =>
    rw [source] at built
    dsimp only at built
    cases outcome : Driver.targetOutcome (Driver.productionProfile backend target ssaWork imageStack)
        admitted with
    | error failed => rw [outcome] at built; cases built
    | ok assembly =>
      rw [outcome] at built
      cases built
      obtain ⟨output, staged, assembled⟩ := Driver.targetOutcome_ok outcome
      exact ⟨admitted, output, rfl, staged, assembled⟩

/-- A recorded refusal stage, manifest identity and language-rules version against the replayed
project's `manifest`: the manifest resolves to that identity and version (the CLI resolves it
before the source limits, so a source-stage refusal also requires a manifest the CLI accepts), and
the profile of a target-phase or stack-policy stage has the project's SSA work limit and image stack
budget (`ProjectMatches`). -/
def RefusalStage.ProjectMatches (manifest : Option ByteArray)
    (identity : Driver.Project.ManifestIdentity) (version : ConcreteSpec.Project.LanguageRulesVersion) :
    RefusalStage → Prop
  | .shared => (manifestSelection manifest).map (fun s => (s.1, s.2.1)) = some (identity, version)
  | .target profile _ | .stack profile _ =>
    Certificate.ProjectMatches manifest identity version profile.maxSSAWork profile.maxImageStackBytes

/-- A stage `concrete build` selects at the effective SSA work limit and image stack budget of
`manifest`, recorded with the identity and version `manifest` resolves to, matches the project. -/
theorem RefusalStage.Selects.projectMatches {backend : Interfaces.BackendKind}
    {target : Backend.LCB.Target} {manifest : Option ByteArray}
    {identity : Driver.Project.ManifestIdentity}
    {version : ConcreteSpec.Project.LanguageRulesVersion} {ssaWork imageStack : Nat}
    (resolved : Certificate.ProjectMatches manifest identity version ssaWork imageStack) :
    ∀ {stage : RefusalStage}, stage.Selects backend target ssaWork imageStack →
      stage.ProjectMatches manifest identity version
  | .shared, _ => by
    change (manifestSelection manifest).map (fun s => (s.1, s.2.1)) = some (identity, version)
    rw [resolved]; rfl
  | .target _ _, selected | .stack _ _, selected => by
    cases selected
    exact resolved

/-- Whether the kernel evaluates the replay of a refusal at this stage (`Evidence.Replay.replayRefusal`). It
does for the source stage and the target phase, which end before the assembly. A stack-policy stage also
replays LCB's body assembly, which the kernel reduces only on the verified path (`lcbPath`): the
compatibility emitter's, for the Linux targets, does not reduce. And where the stage records an image, the
replay computes the image's stack demand (`Driver.imageStackDemand`), which does not reduce either (tried on
the `answer` LLVM image). No theorem states what the kernel reduces: the controls
(`ConcreteChecks.Evidence.ReplayRefusal`, `ReplayStackPolicy`) have it evaluate stages of the first kind. -/
def RefusalStage.kernelEvaluates : RefusalStage → Bool
  | .shared | .target _ _ => true
  | .stack _ (some _) => false
  | .stack profile none =>
    match profile.backend with
    | .llvm => true
    | .lcb => decide (lcbPath profile.backendTarget = .lcbVerified)

/-- The evidence of a refusal at this stage whose digest is `d`: `kernelChecked` where the kernel evaluates
the replay, `compilerChecked` where only compiled code does. The producer records it and replay requires
exactly it. -/
def RefusalStage.evidence (stage : RefusalStage) (d : Digest .evidence) : EdgeEvidence :=
  if stage.kernelEvaluates then .kernelChecked d else .compilerChecked d

/-- Refusal-certificate validation at the registered boundary, with the evidence reader `read`: the
schema version is the library's record format, the identity is the input's and the context's, the graph
is ordered, every node is a refusal node, one node with the stage's evidence (`RefusalStage.evidence`)
replays the refusal at the certificate's recorded stage and profile through the registered driver
(`RegistryRefusalAt`), and the
recorded manifest identity, language-rules version and stage's SSA work limit and image stack budget are
the replayed project's (`RefusalStage.ProjectMatches`). -/
def RegistryRefusalChecks (read : Digest .evidence → Prop → Prop) (ctx : ReplayContext)
    (input : Stages.Input) (manifest image : Option ByteArray) (c : RefusalCertificate) : Prop :=
  c.schemaVersion = Evidence.Records.format ∧ IdentityMatches ctx input c.identity ∧
  OrderedGraph c.evidenceGraph ∧
  Replays read c.evidenceGraph .refusal c.stage.evidence (RegistryRefusalAt input manifest image c.stage c.refusal) ∧
  (∀ node ∈ c.evidenceGraph, node.obligation = .refusal) ∧
  c.stage.ProjectMatches manifest c.identity.manifest c.identity.languageRules

/-- A refusal certificate with an empty evidence graph replays no refusal. -/
example (read : Digest .evidence → Prop → Prop) (ctx : ReplayContext) (input : Stages.Input)
    (manifest image : Option ByteArray) (c : RefusalCertificate) (empty : c.evidenceGraph = []) :
    ¬ RegistryRefusalChecks read ctx input manifest image c := by
  rintro ⟨_, _, _, ⟨_, ⟨node, member, _, _⟩, _⟩, _⟩
  rw [empty] at member
  exact List.not_mem_nil member

/-- The receipt envelope against the replay context: the format (its certificate's claim's, stored
once) is the library's record format, the executable digest is the published executable's, the
pre-link certificate digest is that of the canonical encoding of the receipt's own certificate,
and the replay commands and execution-trust list are the context's. -/
def ReceiptEnvelope (ctx : ReplayContext) (exe : ByteArray) (r : Receipt) : Prop :=
  r.certificate.claim.format = Evidence.Records.format ∧
  Digest.sha .executable exe = some r.executable ∧
  Digest.sha .preLinkCertificate (payload r.certificate) = some r.certificateDigest ∧
  r.replay = ctx.commands ∧
  r.executionTrust = ctx.executionTrust

/-- **Admission in both graphs**: the SSA-pass nodes of the receipt's certificate graph and of its
own graph are admitted against the selected run (`SSAPassAdmission`), by the same rule. -/
def ReceiptSSAPassAdmission {key : Driver.InstanceKey} (inst : Driver.ExecutableInstance key)
    (p : Driver.ProfileFor key.backend) (input : Stages.Input) (r : Receipt) : Prop :=
  SSAPassAdmission inst p input r.certificate.evidenceGraph ∧ SSAPassAdmission inst p input r.evidenceGraph

open ConcreteSpec.StageInterface ConcreteSpec.StageGrammar in
/-- The Slice 0 surface program the registered frontend reads from the input: the registered
lexer's token stream, the registered parser's tree and its decoded surface program, the frontend
`Slice0EndToEnd.registered_refines` and `Chain.SourceImage` state the source program by. -/
def SourceProgram (input : Stages.Input) (program : ConcreteSpec.Surface0.Program) : Prop :=
  ∃ stream ast tree, Lex.lexStream input.stageSource = .ok stream ∧
    (Interfaces.parserEntry (sliceParser slice0) (sliceParser_nonExhausted slice0)).run stream =
      .ok ast ∧
    cast (sliceGrammarStartShape slice0) ast.tree = .inl tree ∧
    Elab.surfaceProgram tree = some program

open ConcreteSpec.StageInterface ConcreteSpec.StageGrammar in
/-- **The frontend as the kernel evaluates it**: the surface program the registered frontend reads
from a loaded input, by the registered lexer's token stream, the certified sparse engine's parse
(the registered parser's, `Parse.KernelEval.parserEntry_run_of_sparse`) and its decoded surface
program. It produces the program a `SourceProgram` replay is over (`sourceProgram_of_frontend`). -/
def frontend (input : Stages.Input) : Option ConcreteSpec.Surface0.Program := do
  let stream ← (Lex.lexStream input.stageSource).toOption
  let ast ← (Parse.KernelEval.runEarlySparse stream.parserView).2.bind (·.toOption)
  match cast (sliceGrammarStartShape slice0) ast.tree with
  | .inl tree => Elab.surfaceProgram tree
  | .inr _ => none

open ConcreteSpec.StageInterface ConcreteSpec.StageGrammar in
/-- The program the frontend evaluates to is the one the registered frontend reads. -/
theorem sourceProgram_of_frontend {input : Stages.Input} {program : ConcreteSpec.Surface0.Program}
    (h : frontend input = some program) : SourceProgram input program := by
  unfold frontend at h
  obtain ⟨stream, lexed, h⟩ := Option.bind_eq_some_iff.mp h
  obtain ⟨ast, parsed, h⟩ := Option.bind_eq_some_iff.mp h
  obtain ⟨res, hres, hast⟩ := Option.bind_eq_some_iff.mp parsed
  have entry := Parse.KernelEval.parserEntry_run_of_sparse (slice := slice0) hres
  cases res with
  | error _ => cases hast
  | ok _ =>
    cases hast
    cases hlex : Lex.lexStream input.stageSource with
    | error _ => rw [hlex] at lexed; cases lexed
    | ok _ =>
      rw [hlex] at lexed
      cases lexed
      split at h
      · next tree shape => exact ⟨stream, _, tree, hlex, entry, shape, h⟩
      · cases h

/-- The registered frontend reads at most one program from an input. -/
theorem SourceProgram.unique {input : Stages.Input} {program program' : ConcreteSpec.Surface0.Program}
    (h : SourceProgram input program) (h' : SourceProgram input program') : program = program' := by
  obtain ⟨stream, ast, tree, lexed, parsed, shape, decoded⟩ := h
  obtain ⟨stream', ast', tree', lexed', parsed', shape', decoded'⟩ := h'
  cases Except.ok.inj (lexed.symm.trans lexed')
  cases Except.ok.inj (parsed.symm.trans parsed')
  cases Sum.inl.inj (shape.symm.trans shape')
  exact Option.some.inj (decoded.symm.trans decoded')

/-- The Slice 0 source semantics' observation of a program in a project: that of its final state,
as the kernel evaluates it. -/
def sourceObservation (project : ConcreteSpec.Core.SourcePathSpan.Project)
    (program : ConcreteSpec.Surface0.Program) : Option ConcreteSpec.Transition.Observation :=
  ConcreteSpec.Slice0Source.observe (project, program)
    (.done (ConcreteSpec.Slice0Source.eval program))

/-- The source semantics observes what `sourceObservation` evaluates to. -/
theorem observes_of {project : ConcreteSpec.Core.SourcePathSpan.Project}
    {program : ConcreteSpec.Surface0.Program} (h : (sourceObservation project program).isSome) :
    ConcreteSpec.Slice0Source.Execution.observes (project, program)
      ((sourceObservation project program).get h) :=
  ConcreteSpec.Slice0Source.observes_iff.mpr (Option.some_get h).symm

/-- The replay of a receipt's image binding at the selection's slice: none for a driver-attested
image (its correspondence is the handoff and the named premises of `Premises.Slice0LCBImage`); for
an image-validated one, the selection is at Slice 0, and the binding's evidence
replays its claim through the verifier's reference registry (`ImageClaim.Replays`) at the
certificate's profile, over the published executable and the source project and program the
registered frontend reads from the input. Image validation exists at Slice 0 only: its source
program is read by the Slice 0 grammar (`SourceProgram`) and its claim is over the Slice 0 source
semantics (`ImageClaim.proposition`), so an image-validated binding at a selection of another slice
never replays (`ImageBindingReplays.slice0`). -/
def ImageBindingReplays (read : Digest .evidence → Prop → Prop) (references : NativeReferenceRegistry)
    (slice : ConcreteSpec.StageInterface.Slice) (input : Stages.Input) (profile : Profile)
    (exe : ByteArray) : ImageBinding → Prop
  | .driverAttested => True
  | .imageValidated claim d => slice = ConcreteSpec.StageInterface.slice0 ∧
    ∃ program, SourceProgram input program ∧
      Checked read d (claim.Replays references profile input.project program exe)

/-- **An image-validated binding replays only at Slice 0.** -/
theorem ImageBindingReplays.slice0 {read : Digest .evidence → Prop → Prop} {references : NativeReferenceRegistry}
    {slice : ConcreteSpec.StageInterface.Slice} {input : Stages.Input} {profile : Profile}
    {exe : ByteArray} {claim : ImageClaim} {d : Digest .evidence}
    (replays : ImageBindingReplays read references slice input profile exe (.imageValidated claim d)) :
    slice = ConcreteSpec.StageInterface.slice0 :=
  replays.1

/-- Receipt validation at the registered LCB boundary: every conjunct of the retired scalar
`ReceiptChecks` (and of its `PreLinkValid`) that does not name the scalar run. The receipt
envelope, the certificate's envelope (`PreLinkEnvelope`), its tool pins and the handoff from
the exact registered output (`PreLinkToolsMatch`), the note over the build's linked image
(`NoteMatches`), the evidence graph (`ReceiptGraphChecks`), the admission of SSA-pass nodes in both
graphs against the selected run (`ReceiptSSAPassAdmission`), and the BIR carrier and output
being those of the selected instance's run at the certificate's recorded profile
(`InstanceRunAt`), which
restores `PreLinkValid`'s `BIRSlotsFit c.profile out.bir` and binds the rest of the profile to
the run as described there, including its recorded SSA work limit, which with the recorded image stack
budget, manifest identity and language-rules version must be the replayed project's selection
(`ProjectMatches` against the root `manifest`). The frontend, BIR and backend
correspondence evidence and the certificate's own evidence-graph shape over those obligations
stay with ISS-0157; an image-validated binding's replay is the conjunct `ValidatedReceiptChecks`
adds. The certificate's recorded claim is the selection's (`Driver.selectClaim`,
`SelectedReceiptChecks`), and every encoding is fixed. -/
def RegistryReceiptChecks {slice : ConcreteSpec.StageInterface.Slice} {route : Interfaces.Route}
    (ctx : ReplayContext)
    (tools : NativeTools) (format : NoteFormat) (input : Stages.Input) (manifest : Option ByteArray)
    (r : Receipt)
    (sel : ClaimSelection ⟨slice, .lcb, route⟩ ⟨Premises.RegistryLCBProfile r.certificate.profile, rfl⟩)
    (bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice)
      (Premises.RegistryLCBProfile r.certificate.profile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile r.certificate.profile))
    (build : Premises.RegistryLCBBuild) (exe : ByteArray) : Prop :=
  ReceiptEnvelope ctx exe r ∧
  PreLinkEnvelope ctx input r.certificate bir output build ∧
  PreLinkToolsMatch ctx tools r.certificate output build ∧
  NoteMatches format r.certificate r.certificateDigest .lcb build.image exe r.note ∧
  ReceiptGraphChecks r ∧
  ReceiptSSAPassAdmission sel.inst sel.profile input r ∧
  InstanceRunAt sel.inst sel.profile input bir output ∧
  ProjectMatches manifest r.certificate.identity.manifest r.certificate.identity.languageRules
    r.certificate.profile.maxSSAWork r.certificate.profile.maxImageStackBytes ∧
  r.certificate.claim = sel.claim

/-- Receipt replay at the shared selection: the certificate's recorded claim and the LCB profile
its recorded profile selects choose the instance and the codec from the registration
(`Driver.selectClaim`), and the receipt passes the checks at that selection. -/
def SelectedReceiptChecks (registry : ClaimRegistry) {slice : ConcreteSpec.StageInterface.Slice}
    (route : Interfaces.Route) (ctx : ReplayContext) (tools : NativeTools) (format : NoteFormat)
    (input : Stages.Input) (manifest : Option ByteArray) (r : Receipt)
    (bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice)
      (Premises.RegistryLCBProfile r.certificate.profile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile r.certificate.profile))
    (build : Premises.RegistryLCBBuild) (exe : ByteArray) : Prop :=
  ∃ sel, Driver.selectClaim registry ⟨slice, .lcb, route⟩
      ⟨Premises.RegistryLCBProfile r.certificate.profile, rfl⟩ r.certificate.claim = .ok sel ∧
    RegistryReceiptChecks ctx tools format input manifest r sel bir output build exe

/-! ## What an SSA-pass correspondence fact establishes (obligation 3 of "Obligations for 7d.4") -/

/-- **The node an SSA-pass correspondence fact is projected from**: a node of the graph `graph`
with the SSA-pass obligation and the SSA-pass payload `q`, of which `fact` is the projection, the
established `ssaPassCorrespondence` fact depending on that node alone (`EvidenceNode.fact`). -/
def SSAPassFact (graph : List EvidenceNode) (fact : Fact) (q : Driver.Slice1.SSAPassPayload (Digest .ssa)) :
    Prop :=
  ∃ node ∈ graph, node.obligation = .ssaPasses ∧ node.evidence = .ssaPass q ∧
    fact = ⟨.ssaPassCorrespondence, .established, [node.id]⟩

/-- A fact the graph checks project with the judgment `ssaPassCorrespondence` is the projection of
a node with the SSA-pass obligation, in the certificate's graph or the receipt's: the established
fact that depends on that node alone. -/
theorem GraphChecks.ssaPassNode {certificateGraph graph : List EvidenceNode} {facts : List Fact}
    {openPremises : List ExternalPremise} {binding : ImageBinding} {path : LoweringPath}
    (checks : GraphChecks certificateGraph graph facts openPremises binding path) {fact : Fact}
    (member : fact ∈ facts) (judgment : fact.judgment = .ssaPassCorrespondence) :
    ∃ node ∈ certificateGraph ++ graph, node.obligation = .ssaPasses ∧
      fact = ⟨.ssaPassCorrespondence, .established, [node.id]⟩ := by
  rw [checks.2.1] at member
  obtain ⟨node, inGraph, projected⟩ := List.mem_filterMap.mp member
  refine ⟨node, inGraph, ?_⟩
  unfold EvidenceNode.fact at projected
  split at projected <;> (try cases projected) <;> first | exact ⟨‹_›, rfl⟩ | cases judgment

/-- An admitted graph's node with the SSA-pass obligation carries a payload whose fields are the
run's. -/
private theorem ReceiptSSAPassAdmission.payload {key : Driver.InstanceKey}
    {inst : Driver.ExecutableInstance key} {p : Driver.ProfileFor key.backend} {input : Stages.Input}
    {r : Receipt} (admitted : ReceiptSSAPassAdmission inst p input r) {c : Driver.Carriers key.slice p.val}
    (carried : Driver.carriersFor inst p (input.stageSourceFor key.slice) = .ok c) {node : EvidenceNode}
    (inGraph : node ∈ r.certificate.evidenceGraph ++ r.evidenceGraph) (obligation : node.obligation = .ssaPasses) :
    ∃ q, node.evidence = .ssaPass q ∧ ssaFieldsOf (inst.passes p) c = some q.toFields := by
  rcases List.mem_append.mp inGraph with inCertificate | inReceipt
  · exact (admitted.1 c carried).payload inCertificate obligation
  · exact (admitted.2 c carried).payload inReceipt obligation

/-- **An SSA-pass correspondence fact at another slice's run is refused**: at a selected run of an
instance outside Slice 1, admission in both graphs and the graph checks leave no
`ssaPassCorrespondence` fact. -/
theorem ssaPassCorrespondence_other {key : Driver.InstanceKey} {inst : Driver.ExecutableInstance key}
    {p : Driver.ProfileFor key.backend} {input : Stages.Input}
    {bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage key.slice) p.val}
    {output : Interfaces.BackendOutput p.val} (other : key.slice ≠ ConcreteSpec.StageInterface.sliceOne)
    (ran : InstanceRunAt inst p input bir output) {r : Receipt} (graph : ReceiptGraphChecks r)
    (admitted : ReceiptSSAPassAdmission inst p input r) {fact : Fact} (member : fact ∈ r.facts) :
    fact.judgment ≠ .ssaPassCorrespondence := fun judgment => by
  obtain ⟨c, carried, -, -⟩ := ran
  obtain ⟨node, inGraph, obligation, -⟩ := graph.ssaPassNode member judgment
  obtain ⟨q, -, fields⟩ := admitted.payload carried inGraph obligation
  rw [ssaFieldsOf_other c other] at fields
  cases fields

/-- **The SSA endpoints of a Slice 1 run, named and related.** At a Slice 1 run of the bundle
`passes` at `profile` with carriers `c`: the bundle's `buildSSA` hands off `built` from the run's
Memory carrier, its SSA passes hand on `passed` from it, which is the run's SSA carrier, the payload
`q` names those endpoints (`Driver.Slice1.SSAPassPayload.Names` under `ssaDigest`), and they are
related by `Driver.Slice1.SSAPassExact`. -/
def SSAPassEndpoints {profile : Interfaces.Profile} (passes : Interfaces.Passes ConcreteSpec.StageInterface.sliceOne profile)
    (c : Driver.Carriers ConcreteSpec.StageInterface.sliceOne profile) (q : Driver.Slice1.SSAPassPayload (Digest .ssa)) :
    Prop :=
  ∃ built passed,
    (Interfaces.registry passes).buildSSA.run c.memory = .ok built ∧
    (Interfaces.registry passes).ssaPasses.run built = .ok passed ∧
    passed.1 = c.ssa ∧ q.Names ssaDigest built passed ∧ Driver.Slice1.SSAPassExact profile built passed

/-- **An SSA-pass correspondence fact at a selected Slice 1 run, for every registry.** Let a
receipt pass the graph checks and admission in both graphs at the run of any instance `inst` at a
Slice 1 key, profile `p` and input, with carriers `bir` and `output` (`InstanceRunAt`). Every
`ssaPassCorrespondence` fact of the receipt is the projection of a node of its graphs carrying a
payload `q` (`SSAPassFact`), and `q` names the SSA endpoints of that run, which
`Driver.Slice1.SSAPassExact` relates (`SSAPassEndpoints`): admission accepts only the registered
passes' endpoints (`ssaFieldsOf_names`), whatever bundle `inst` runs. -/
theorem ssaPassCorrespondence_of_admitted {backend : Interfaces.BackendKind} {route : Interfaces.Route}
    {inst : Driver.ExecutableInstance ⟨ConcreteSpec.StageInterface.sliceOne, backend, route⟩}
    {p : Driver.ProfileFor backend} {input : Stages.Input}
    {bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage ConcreteSpec.StageInterface.sliceOne) p.val}
    {output : Interfaces.BackendOutput p.val}
    (ran : InstanceRunAt inst p input bir output) {r : Receipt} (graph : ReceiptGraphChecks r)
    (admitted : ReceiptSSAPassAdmission inst p input r) {fact : Fact} (member : fact ∈ r.facts)
    (judgment : fact.judgment = .ssaPassCorrespondence) :
    ∃ c, Driver.carriersFor inst p (input.stageSourceFor ConcreteSpec.StageInterface.sliceOne) = .ok c ∧
      c.bir = bir ∧ c.output = output ∧
      ∃ q, SSAPassFact (r.certificate.evidenceGraph ++ r.evidenceGraph) fact q ∧
        SSAPassEndpoints (inst.passes p) c q := by
  obtain ⟨c, carried, rfl, rfl⟩ := ran
  obtain ⟨node, inGraph, obligation, projected⟩ := graph.ssaPassNode member judgment
  obtain ⟨q, evidence, fields⟩ := admitted.payload carried inGraph obligation
  obtain ⟨built, passed, ssaBuilt, passedRan, names, exact⟩ := ssaFieldsOf_names fields
  obtain ⟨built', passed', _, ssaBuilt', passedRan', carrier, -⟩ :=
    Driver.carriers_ssa (inst.passes p) route _ carried
  cases ssaBuilt.symm.trans ssaBuilt'
  cases passedRan.symm.trans passedRan'
  exact ⟨c, carried, rfl, rfl, q, ⟨node, inGraph, obligation, evidence, projected⟩,
    built, passed, ssaBuilt, passedRan, carrier, names, exact⟩

/-- **An SSA-pass correspondence fact at the Slice 1 registration's selected run.** Let the Slice 1
registration (`slice1Claims`) select `sel` at a Slice 1 key and profile `p`, and let a receipt pass
the graph checks and admission in both graphs at that selection's run on the input, with carriers
`bir` and `output` (`InstanceRunAt`). Every `ssaPassCorrespondence` fact of the receipt is then the
projection of a node carrying a payload `q` (`SSAPassFact`) at the Slice 1 bundle's run (derived
from the registration, `Driver.slice1Claims_carriers`), and `q` names that run's SSA endpoints,
which `Driver.Slice1.SSAPassExact` relates (`SSAPassEndpoints`,
`ssaPassCorrespondence_of_admitted`); `Driver.Slice1.SSAPassPayload.exact_of_names` states the same
relation of that run's endpoints for every payload naming them. -/
theorem ssaPassCorrespondence_of_fact {reader : ClaimEvidence ConcreteSpec.StageInterface.sliceOne}
    {backend : Interfaces.BackendKind} {route : Interfaces.Route} {p : Driver.ProfileFor backend}
    {claim : Driver.ClaimId}
    {sel : ClaimSelection ⟨ConcreteSpec.StageInterface.sliceOne, backend, route⟩ p}
    (selected : Driver.selectClaim (slice1Claims reader) ⟨ConcreteSpec.StageInterface.sliceOne, backend, route⟩
      p claim = .ok sel)
    {input : Stages.Input}
    {bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage ConcreteSpec.StageInterface.sliceOne) p.val}
    {output : Interfaces.BackendOutput p.val}
    (ran : InstanceRunAt sel.inst p input bir output) {r : Receipt} (graph : ReceiptGraphChecks r)
    (admitted : ReceiptSSAPassAdmission sel.inst p input r) {fact : Fact} (member : fact ∈ r.facts)
    (judgment : fact.judgment = .ssaPassCorrespondence) :
    ∃ c, Driver.carriers (Driver.Slice1.passes p.val) route
        (input.stageSourceFor ConcreteSpec.StageInterface.sliceOne) = .ok c ∧ c.bir = bir ∧ c.output = output ∧
      ∃ q, SSAPassFact (r.certificate.evidenceGraph ++ r.evidenceGraph) fact q ∧
        SSAPassEndpoints (Driver.Slice1.passes p.val) c q := by
  obtain ⟨c, carried, hbir, houtput, q, projected, endpoints⟩ :=
    ssaPassCorrespondence_of_admitted ran graph admitted member judgment
  rw [Driver.slice1Claims_inst selected] at endpoints
  exact ⟨c, (Driver.slice1Claims_carriers selected _).symm.trans carried, hbir, houtput, q, projected, endpoints⟩

/-- **The SSA-pass correspondence at a selected receipt** (`ssaPassCorrespondence_of_fact` at the LCB
boundary): a receipt passing `SelectedReceiptChecks` of the Slice 1 registration on a Slice 1 run
has, for each `ssaPassCorrespondence` fact, the Slice 1 run of the recorded profile with carriers
`bir` and `output`, the node and payload the fact is projected from (`SSAPassFact`), and the run's
SSA endpoints named by that payload and related (`SSAPassEndpoints`). -/
theorem SelectedReceiptChecks.ssaPassCorrespondence
    {reader : ClaimEvidence ConcreteSpec.StageInterface.sliceOne} {route : Interfaces.Route}
    {ctx : ReplayContext} {tools : NativeTools} {format : NoteFormat} {input : Stages.Input}
    {manifest : Option ByteArray} {r : Receipt}
    {bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage ConcreteSpec.StageInterface.sliceOne)
      (Premises.RegistryLCBProfile r.certificate.profile)}
    {output : Interfaces.LCBInput (Premises.RegistryLCBProfile r.certificate.profile)}
    {build : Premises.RegistryLCBBuild} {exe : ByteArray}
    (checks : SelectedReceiptChecks (slice1Claims reader) route ctx tools format input manifest r bir output build
      exe) {fact : Fact} (member : fact ∈ r.facts) (judgment : fact.judgment = .ssaPassCorrespondence) :
    ∃ c, Driver.carriers (Driver.Slice1.passes (Premises.RegistryLCBProfile r.certificate.profile)) route
        (input.stageSourceFor ConcreteSpec.StageInterface.sliceOne) = .ok c ∧ c.bir = bir ∧
      c.output = output ∧ ∃ q, SSAPassFact (r.certificate.evidenceGraph ++ r.evidenceGraph) fact q ∧
        SSAPassEndpoints (Driver.Slice1.passes (Premises.RegistryLCBProfile r.certificate.profile)) c q := by
  obtain ⟨sel, selected, -, -, -, -, graph, admitted, ran, -⟩ := checks
  exact ssaPassCorrespondence_of_fact selected ran graph admitted member judgment

/-- **Receipt validation with the image binding's replay**: the registered checks
(`RegistryReceiptChecks`) and, for an image-validated binding, the replay of its claim through the
verifier's reference registry `references` under the selection's evidence reader
(`ImageBindingReplays`; a driver-attested binding replays trivially). It gives the image step's
source-to-image correspondence (`ValidatedReceiptChecks.sourceImageObservations`). The
image-validated receipt `concrete build` publishes passes it (`Concrete.NativeImage.Receipt.issue_sound`). -/
def ValidatedReceiptChecks {slice : ConcreteSpec.StageInterface.Slice} {route : Interfaces.Route}
    (ctx : ReplayContext) (references : NativeReferenceRegistry)
    (tools : NativeTools) (format : NoteFormat) (input : Stages.Input) (manifest : Option ByteArray)
    (r : Receipt)
    (sel : ClaimSelection ⟨slice, .lcb, route⟩ ⟨Premises.RegistryLCBProfile r.certificate.profile, rfl⟩)
    (bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice)
      (Premises.RegistryLCBProfile r.certificate.profile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile r.certificate.profile))
    (build : Premises.RegistryLCBBuild) (exe : ByteArray) : Prop :=
  RegistryReceiptChecks ctx tools format input manifest r sel bir output build exe ∧
  ImageBindingReplays sel.codec.evidence references slice input r.certificate.profile exe r.binding

/-- **The image step of an image-validated receipt.** A receipt that passes the validated checks
with an image-validated binding gives, for the source program the registered frontend reads from
its input, the source-to-image correspondence (`Premises.SourceImageObservations`) of the published
executable under the registered reference and policy of its target, with any intermediate views. -/
theorem ValidatedReceiptChecks.sourceImageObservations {slice : ConcreteSpec.StageInterface.Slice}
    {route : Interfaces.Route} {ctx : ReplayContext} {references : NativeReferenceRegistry}
    {tools : NativeTools} {format : NoteFormat} {input : Stages.Input} {manifest : Option ByteArray}
    {r : Receipt}
    {sel : ClaimSelection ⟨slice, .lcb, route⟩ ⟨Premises.RegistryLCBProfile r.certificate.profile, rfl⟩}
    {bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice)
      (Premises.RegistryLCBProfile r.certificate.profile)}
    {output : Interfaces.LCBInput (Premises.RegistryLCBProfile r.certificate.profile)}
    {build : Premises.RegistryLCBBuild} {exe : ByteArray} {claim : ImageClaim}
    {d : Digest .evidence}
    (checks : ValidatedReceiptChecks ctx references tools format input manifest r sel bir output build exe)
    (validated : r.binding = .imageValidated claim d) :
    ∃ program, SourceProgram input program ∧ ∃ reg, references r.certificate.profile.target = some reg ∧
      ∀ views : NativeModels reg.Env r.certificate.profile reg.reference,
        Premises.SourceImageObservations (reg.policy.models views) input.project program exe := by
  have replay := checks.2
  rw [validated] at replay
  obtain ⟨-, program, source, replays, _⟩ := replay
  exact ⟨program, source, replays.sourceImageObservations⟩

/-- **Control: image validation is refused at another slice.** A receipt whose binding is
image-validated fails the validated checks at a selection of any slice other than Slice 0, whatever
its other fields; at Slice 0 the same binding replays (`ConcreteChecks.NativeImage.ImageClaims`,
`production_bindings`). -/
theorem ValidatedReceiptChecks.imageValidated_slice0 {slice : ConcreteSpec.StageInterface.Slice}
    {route : Interfaces.Route} {ctx : ReplayContext} {references : NativeReferenceRegistry}
    {tools : NativeTools} {format : NoteFormat} {input : Stages.Input} {manifest : Option ByteArray}
    {r : Receipt}
    {sel : ClaimSelection ⟨slice, .lcb, route⟩ ⟨Premises.RegistryLCBProfile r.certificate.profile, rfl⟩}
    {bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice)
      (Premises.RegistryLCBProfile r.certificate.profile)}
    {output : Interfaces.LCBInput (Premises.RegistryLCBProfile r.certificate.profile)}
    {build : Premises.RegistryLCBBuild} {exe : ByteArray} {claim : ImageClaim}
    {d : Digest .evidence} (other : slice ≠ ConcreteSpec.StageInterface.slice0)
    (validated : r.binding = .imageValidated claim d) :
    ¬ ValidatedReceiptChecks ctx references tools format input manifest r sel bir output build exe := by
  intro checks
  have replay := checks.2
  rw [validated] at replay
  exact other replay.1

/-- Validated receipt replay at the shared selection: the certificate's recorded claim and the LCB
profile its recorded profile selects choose the instance and the evidence reader from the
registration (`Driver.selectClaim`), and the receipt passes the validated checks at that selection. -/
def SelectedValidatedReceiptChecks (registry : ClaimRegistry) {slice : ConcreteSpec.StageInterface.Slice}
    (route : Interfaces.Route) (ctx : ReplayContext) (references : NativeReferenceRegistry)
    (tools : NativeTools) (format : NoteFormat)
    (input : Stages.Input) (manifest : Option ByteArray) (r : Receipt)
    (bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice)
      (Premises.RegistryLCBProfile r.certificate.profile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile r.certificate.profile))
    (build : Premises.RegistryLCBBuild) (exe : ByteArray) : Prop :=
  ∃ sel, Driver.selectClaim registry ⟨slice, .lcb, route⟩
      ⟨Premises.RegistryLCBProfile r.certificate.profile, rfl⟩ r.certificate.claim = .ok sel ∧
    ValidatedReceiptChecks ctx references tools format input manifest r sel bir output build exe

example : OrderedGraph [⟨0, .frontend, .driverAttested, []⟩,
    ⟨1, .bir, .driverAttested, [0]⟩] := by
  refine ⟨by decide, by decide, ?_⟩
  intro node membership
  simp only [List.mem_cons, List.not_mem_nil, or_false] at membership
  rcases membership with rfl | rfl
  · exact ⟨List.nodup_nil, fun _ h => by cases h⟩
  · refine ⟨by decide, ?_⟩
    intro id member
    have h : id = 0 := List.mem_singleton.mp member
    subst id
    exact ⟨by decide, _, List.Mem.head _, rfl⟩

example : ¬ OrderedGraph [⟨0, .frontend, .driverAttested, [0]⟩] := by
  intro h
  have cycle := (h.2.2 _ (List.Mem.head _)).2 0 (List.Mem.head _)
  exact Nat.lt_irrefl _ cycle.1

end Concrete.Certificate

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- `Concrete.Evidence.Replay` and `ConcreteChecks.Certificate.Fixtures` unfold these, so their
-- equation lemmas are realized here.
#guard_msgs (drop info) in #print axioms Concrete.Certificate.ImageBinding.finalEvidence.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Certificate.ImageBinding.finalEvidence.eq_2
#guard_msgs (drop info) in #print axioms Concrete.Certificate.ImageDependencies.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Certificate.ImageDependencies.eq_2
#guard_msgs (drop info) in #print axioms Concrete.Certificate.ImageBinding.openPremises.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Certificate.ImageBinding.openPremises.eq_2
#guard_msgs (drop info) in #print axioms Concrete.Certificate.HasDependencies.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Certificate.HasEvidence.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Certificate.OrderedGraph.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Certificate.manifestSelection.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Certificate.EdgeEvidence.isSSAPass.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Certificate.EdgeEvidence.isSSAPass.eq_2
#guard_msgs (drop info) in #print axioms Concrete.Certificate.EdgeEvidence.isSSAPass._sparseCasesOn_1.else_eq
