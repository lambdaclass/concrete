import Concrete.Evidence.Replay

/-!
# The receipt producer (R-0743 step 7d.4)

`Produce.lcbReceipt registry claim profile tools inputs` is the receipt a build of the registered
LCB instance records: it selects the claim's instance with the shared selection of build and
replay (`Driver.selectClaim`), runs it on the source as replay does (`Driver.KernelEval.carriersSparse`,
the registered run by `Driver.KernelEval.carriersSparse_eq`), and records the
digest of every payload `Replay.check` recomputes, the native digests and the replay environment
it is handed, with the evidence graph of a driver-attested image (`graph`). It takes the same
`Replay.Inputs` the verifier hands the checked term, receipt bytes excepted, so it records exactly
what replay will compare.

**Completeness** (`lcbReceipt_check`): for every registry, claim, profile, tool pins and inputs,
a receipt the producer returns passes `Replay.check` on its own file encoding: what a build
records is what replay accepts, for all inputs, with no producer equation taken as a hypothesis.
(The controls of `RegistryReceiptChecks` in `Concrete.Certificate` still take the producer's
digests as hypotheses, `RunDigests`; moving them onto this producer is listed for the next round.)

The producer refuses (`none`) exactly where replay would: a claim the registry does not select, a
failed run, a published body other than the kernel's assembly on the verified path
(`Replay.KernelBody`), a claim outside the library's record format, a project whose manifest does
not resolve to the profile's SSA work limit, a payload outside SHA-256's domain, and a receipt
file above the replay limit.

**Evidence.** Slice 0 records no per-build witness: the certificate's graph is empty, and the
receipt's graph is the driver-attested image's (`graph`): one open-premise node per premise of
the lowering path and the final image depending on all of them. Per-edge evidence (R-0582, and
the Slice 1 SSA pass node of the reseal branch, which a claim adds to the certificate's graph as
an obligation `.bir` depends on) is added by the claims that have it, under a new format.
-/

namespace Concrete.Evidence.Produce

open Concrete.Certificate Concrete.ImageTheorem
open Concrete.Evidence.Wire.Canonical (payload)
open Replay

/-- The receipt graph of a driver-attested image on `path`: the open-premise node of each premise
of the path, numbered from 0, then the final image, depending on every one of them. -/
def graph (path : LoweringPath) : List EvidenceNode :=
  path.premises.zipIdx.map (fun (p, k) => ⟨k, .external p, .openPremise p.name, []⟩) ++
    [⟨path.premises.length, .finalImage, .driverAttested, List.range path.premises.length⟩]

/-- The graph of a driver-attested image passes the graph checks on every lowering path, with an
empty certificate graph. -/
theorem graph_checks (path : LoweringPath) :
    GraphChecks [] (graph path) (factsFromEvidence ([] ++ graph path)) path.premises .driverAttested path := by
  cases path <;> decide

/-- The pre-link certificate of a run with BIR carrier `bir` and output `output`: the digests of
its source, BIR carrier and LCB payloads, of the published body and runtime assembly, the claim's
evidence digest, the native digests, the manifest's identity and language-rules version, the
pinned backend revision, and the verifier's compiler and specification digests. -/
def certificate (i : Inputs) (claim : Driver.ClaimId) (profile : ImageTheorem.Profile)
    (tools : List PinnedInvocation) {slice : ConcreteSpec.StageInterface.Slice} {p : Interfaces.Profile}
    (bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice) p) (output : Interfaces.LCBInput p) :
    Option PreLinkCertificate := do
  let source ← Digest.sha .source i.input.source
  let (manifest, rules, _) ← manifestSelection i.manifest
  let revision ← pinnedLCBRevision
  let birDigest ← Digest.sha .bir (payload bir)
  let function ← Digest.sha .lcbFunction (payload output.body)
  let job ← Digest.sha .lcbJob (payload (Backend.LCBJob.lcbFunctionJob output.body))
  let siteTable ← Digest.sha .siteTable (payload output.sites)
  let runtimeInput ← Digest.sha .runtimeInput output.runtimeInput
  let evidence ← claimEvidence claim
  let bodyAssembly ← Digest.sha .assembly i.bodyAssemblyFile
  let runtimeAssembly ← Digest.sha .assembly i.runtimeAssemblyFile
  pure ⟨⟨source, i.compiler, i.spec, i.input.path, rules, manifest⟩, profile, lcbPath profile.target,
    birDigest,
    .lcb ⟨revision, LeanCompilerBackend.Verified.compilerBuildIdentity, function, job, siteTable,
      runtimeInput, evidence, evidence, bodyAssembly, runtimeAssembly, i.native.bodyObject,
      i.native.runtimeObject⟩,
    i.native.linkInputs, tools, [], claim⟩

/-- The receipt of certificate `c` with certificate digest `cd`: the verifier's executable digest,
no note, a driver-attested image with its graph, facts and open premises, and the replay
environment. -/
def receipt (i : Inputs) (c : PreLinkCertificate) (cd : Digest .preLinkCertificate) : Receipt :=
  ⟨i.native.executable, none, c, cd, .driverAttested, graph c.loweringPath,
    factsFromEvidence (c.evidenceGraph ++ graph c.loweringPath), c.loweringPath.premises,
    i.executionTrust, i.commands⟩

/-- **The producer.** Select the claim's instance at the LCB profile `profile` selects, run it on
the source (through the certified sparse parse, which is the registered run,
`Driver.KernelEval.carriersSparse_eq`, and which the kernel evaluates), and record the receipt of its certificate, refusing where replay would. -/
def lcbReceipt (registry : ClaimRegistry) (claim : Driver.ClaimId) (profile : ImageTheorem.Profile)
    (tools : List PinnedInvocation) (i : Inputs) : Option Receipt :=
  match Driver.selectClaim registry (claimKey claim) ⟨Premises.RegistryLCBProfile profile, rfl⟩ claim with
  | .error _ => none
  | .ok sel =>
    match Driver.KernelEval.carriersSparse (sel.inst.passes sel.profile) (claimKey claim).route
        (i.input.stageSourceFor (claimKey claim).slice) with
    | some (.ok c) =>
      if kernelBody (lcbPath profile.target) c.output i.bodyAssemblyFile ∧
          claim.format = Evidence.Records.format ∧
          (manifestSelection i.manifest).map (·.2.2) = some profile.maxSSAWork then do
        let cert ← certificate i claim profile tools c.bir c.output
        let cd ← Digest.sha .preLinkCertificate (payload cert)
        let r := receipt i cert cd
        if (Records.receiptFile.encode r).length ≤ Codecs.receiptLimit then some r else none
      else none
    | _ => none

/-- **Completeness of replay for produced receipts.** Every receipt the producer returns passes the
checked term on its own file encoding, with the inputs it was produced from. -/
theorem lcbReceipt_check {registry : ClaimRegistry} {claim : Driver.ClaimId}
    {profile : ImageTheorem.Profile} {tools : List PinnedInvocation} {i : Inputs} {r : Receipt}
    (produced : lcbReceipt registry claim profile tools i = some r) :
    check registry { i with receipt := Records.receiptFile.encode r } = true := by
  unfold lcbReceipt at produced
  split at produced
  · cases produced
  rename_i sel selected
  split at produced
  case h_2 => cases produced
  rename_i c sparse
  split at produced
  case isFalse => cases produced
  rename_i guards
  obtain ⟨body, format, work⟩ := guards
  simp only [bind, Option.bind_eq_some_iff] at produced
  obtain ⟨cert, certified, cd, digest, rest⟩ := produced
  split at rest
  case isFalse => cases rest
  rename_i within
  cases rest
  unfold certificate at certified
  simp only [bind, Option.bind_eq_some_iff, pure, Option.some.injEq] at certified
  obtain ⟨source, hsource, ⟨manifest, rules, w⟩, hmanifest, revision, hrevision, birDigest, hbir, function,
    hfunction, job, hjob, sites, hsites, runtimeInput, hruntimeInput, evidence, hevidence, bodyDigest,
    hbodyDigest, runtimeDigest, hruntimeDigest, rfl⟩ := certified
  have decoded := (Wire.Codec.readWithin_eq_some_iff Records.receiptFile).2 ⟨rfl, within⟩
  unfold check
  dsimp only
  rw [decoded]
  dsimp only [receipt, lcbKey]
  rw [selected]
  dsimp only
  rw [sparse]
  dsimp only
  rw [body, Bool.true_and]
  have project : ProjectMatches i.manifest manifest rules profile.maxSSAWork := by
    simp only [hmanifest, Option.map_some, Option.some.injEq] at work
    subst work
    exact hmanifest
  exact decide_eq_true (inst := Checks.decidable _ _ _ _) ⟨format, rfl, rfl, rfl, graph_checks _, digest, hsource, rfl, rfl, rfl, project, rfl,
    hbir, ⟨hrevision, rfl, hfunction, hjob, hsites, hruntimeInput, hevidence, hevidence, hbodyDigest,
      hruntimeDigest, rfl, rfl⟩, rfl⟩

end Concrete.Evidence.Produce
