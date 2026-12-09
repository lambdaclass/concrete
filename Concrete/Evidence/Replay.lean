import Concrete.Certificate

/-!
# Kernel replay of an LCB receipt (R-0743 step 7d.4)

`Replay.check registry inputs` is the closed Boolean term `concrete verify` asks the kernel to
evaluate (the design, and what stays outside the term, is in `Concrete.Evidence.Codecs`, "Kernel
replay"). It decodes the receipt file, selects the recorded claim's instance, reruns it on the
source, assembles the body on the verified path, decides the evidence graph and checks every
digest it can recompute.

**What the kernel re-derives (owner decision 2026-12-09, round-5 brief of step 7d.4).** The BIR
carrier and the LCB function, job, trap table and runtime input are re-derived by the kernel from
the source (the parse through the certified sparse engine), and on the verified path
(`aarch64-macos`) so is `lcb_body.s`; what the check concludes of them does not rest on
`P_lean_compiler`. The kernel also hashes the published `lcb_body.s` and `lcb_rt.s` itself. Two
outputs of the compiler are not re-derived, because the kernel does not evaluate the pinned
backend's code that produces them (measured this round on the answer program: the compatibility
emitter's assembly on `x86_64-linux` does not reduce, and the runtime lowering, `Native.lowerRuntime`,
ran 132 s and 24 GB without reducing): the body on the compatibility path and `lcb_rt.s` on every
target. They stay bound by their recorded digests and the native handoff
(`Premises.RegistryLCBHandoffs`, `Native.lcb_runtimeLowered`), that is under `P_lean_compiler`
at build time.

`Replay.sound` states what a passing check establishes: the decoded receipt, its selection and
the run's carriers (`InstanceRunAt`), the selection's claim, `KernelBody`, and, against any replay
context the inputs identify (`IdentityOf`: compiler and specification digests, replay commands
and execution-trust list) and any native build whose published files the verifier read
(`ReadsBuild`, with the build's pinned revision and compiler identity, `RevisionOf`):
`ReceiptEnvelope`, `PreLinkEnvelope`, `ReceiptGraphChecks`, the ordered link input digests and
`ProjectMatches`. Those hypotheses are the replay environment's and stay trusted: `IdentityOf` is
`P_replay_identity`; `ReadsBuild` is the verifier's file reads (`P_lean_runtime`) and, for the
objects, link inputs and executable only, its compiled hashing (`P_lean_runtime` with
`P_lean_compiler`); `RevisionOf` is the native build's record. The conjuncts of
`RegistryReceiptChecks` not concluded here (`PreLinkToolsMatch`, `NoteMatches`) name the native
tools and the note format and stay premises of the native handoff; the LLVM and refusal
counterparts are listed in `Concrete.Evidence.Codecs`.
-/

namespace Concrete.Evidence.Replay

open Concrete.Certificate Concrete.ImageTheorem
open Concrete.Evidence.Wire.Canonical (payload)

/-- The digests of the files only the native tools produce, computed outside the term by the
verifier's compiled `Digest.sha` over the published files (`lcb_body.o`, `lcb_rt.o`, the pinned
link inputs in link order, the executable). -/
structure NativeDigests where
  bodyObject : Digest .objectFile
  runtimeObject : Digest .objectFile
  linkInputs : List (Digest .linkInput)
  executable : Digest .executable

/-- What the verifier hands the checked term: the receipt file's bytes, the loaded source, the
root manifest's bytes (`none` in single-file mode), the published `lcb_body.s` and `lcb_rt.s`, the
compiler and specification digests of the verifying library, the replay commands and
execution-trust list of the replay environment, and the native file digests. -/
structure Inputs where
  receipt : List UInt8
  input : Stages.Input
  manifest : Option ByteArray
  bodyAssemblyFile : ByteArray
  runtimeAssemblyFile : ByteArray
  compiler : Digest .compiler
  spec : Digest .spec
  commands : List ReplayCommand
  executionTrust : List String
  native : NativeDigests

/-- The evidence digest Slice 0 records for the adapter and profile correspondence of a run: the
digest of the canonical encoding of the claim, whose root statement the library proves for every
run of the registered instance (`Driver.run_refines`). Slice 0 has no per-build adapter or profile
witness; per-edge evidence (R-0582, ISS-0157) replaces this under a new format. -/
def claimEvidence (claim : Driver.ClaimId) : Option (Digest .evidence) :=
  Digest.sha .evidence (payload claim)

/-- The LCB inputs a certificate records: those the kernel recomputes from the run's `output`, the
digests of the published body and runtime assembly the kernel hashes, the claim's evidence digest,
and the native digests the verifier computed. -/
def LCBInputsAt (i : Inputs) (claim : Driver.ClaimId) {profile : Interfaces.Profile}
    (output : Interfaces.LCBInput profile) : BackendInputs → Prop
  | .lcb l =>
    pinnedLCBRevision = some l.revision ∧
    l.compilerIdentity = LeanCompilerBackend.Verified.compilerBuildIdentity ∧
    Digest.sha .lcbFunction (payload output.body) = some l.function ∧
    Digest.sha .lcbJob (payload (Backend.LCBJob.lcbFunctionJob output.body)) = some l.job ∧
    Digest.sha .siteTable (payload output.sites) = some l.siteTable ∧
    Digest.sha .runtimeInput output.runtimeInput = some l.runtimeInput ∧
    claimEvidence claim = some l.checkedAdapter ∧ claimEvidence claim = some l.checkedProfile ∧
    Digest.sha .assembly i.bodyAssemblyFile = some l.bodyAssembly ∧
    Digest.sha .assembly i.runtimeAssemblyFile = some l.runtimeAssembly ∧
    l.bodyObject = i.native.bodyObject ∧ l.runtimeObject = i.native.runtimeObject
  | .llvm _ => False

instance (i : Inputs) (claim : Driver.ClaimId) {profile : Interfaces.Profile}
    (output : Interfaces.LCBInput profile) (inputs : BackendInputs) :
    Decidable (LCBInputsAt i claim output inputs) :=
  match inputs with
  | .lcb _ => inferInstanceAs (Decidable (_ ∧ _))
  | .llvm _ => inferInstanceAs (Decidable False)

/-- On the verified LCB path the kernel assembles the body itself (`Backend.EmitLCB.assemble`, the
verified emitter, which the kernel evaluates) and the published `lcb_body.s` must be exactly that
assembly. On the compatibility path the emitter is the pinned backend's compatibility emitter,
which the kernel does not evaluate (measured, step 7d.4 round 5): the published file is bound only
by its digest and the native handoff (`Premises.RegistryLCBHandoffs`). -/
def KernelBody (path : LoweringPath) {profile : Interfaces.Profile} (output : Interfaces.LCBInput profile)
    (file : ByteArray) : Prop :=
  path = .lcbVerified → ∃ assembly, Backend.EmitLCB.assemble output = .ok assembly ∧ file = assembly.toUTF8

/-- `KernelBody`, decided: the kernel assembles only on the verified path. -/
def kernelBody (path : LoweringPath) {profile : Interfaces.Profile} (output : Interfaces.LCBInput profile)
    (file : ByteArray) : Bool :=
  match path with
  | .lcbVerified =>
    match Backend.EmitLCB.assemble output with
    | .ok assembly => decide (file = assembly.toUTF8)
    | .error _ => false
  | _ => true

theorem kernelBody_sound {path : LoweringPath} {profile : Interfaces.Profile}
    {output : Interfaces.LCBInput profile} {file : ByteArray} (passed : kernelBody path output file = true) :
    KernelBody path output file := by
  rintro rfl
  unfold kernelBody at passed
  cases assembled : Backend.EmitLCB.assemble output with
  | error _ => rw [assembled] at passed; cases passed
  | ok assembly =>
    rw [assembled] at passed
    exact ⟨assembly, rfl, of_decide_eq_true passed⟩

/-- What the term checks of a decoded receipt `r` against the run's BIR carrier `bir` and its
output `output`. -/
def Checks (i : Inputs) (r : Receipt) {slice : ConcreteSpec.StageInterface.Slice}
    {profile : Interfaces.Profile} (bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice) profile)
    (output : Interfaces.LCBInput profile) : Prop :=
  r.certificate.claim.format = Evidence.Records.format ∧
  r.executable = i.native.executable ∧
  r.replay = i.commands ∧ r.executionTrust = i.executionTrust ∧
  ReceiptGraphChecks r ∧
  Digest.sha .preLinkCertificate (payload r.certificate) = some r.certificateDigest ∧
  Digest.sha .source i.input.source = some r.certificate.identity.source ∧
  r.certificate.identity.sourcePath = i.input.path ∧
  r.certificate.identity.compiler = i.compiler ∧ r.certificate.identity.spec = i.spec ∧
  ProjectMatches i.manifest r.certificate.identity.manifest r.certificate.identity.languageRules
    r.certificate.profile.maxSSAWork ∧
  r.certificate.loweringPath = lcbPath r.certificate.profile.target ∧
  Digest.sha .bir (payload bir) = some r.certificate.bir ∧
  LCBInputsAt i r.certificate.claim output r.certificate.inputs ∧
  r.certificate.orderedLinkInputs = i.native.linkInputs

instance Checks.decidable (i : Inputs) (r : Receipt) {slice : ConcreteSpec.StageInterface.Slice}
    {profile : Interfaces.Profile} (bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice) profile)
    (output : Interfaces.LCBInput profile) : Decidable (Checks i r bir output) :=
  inferInstanceAs (Decidable (_ ∧ _))

/-- The instance key a claim selects on the LCB backend. -/
def claimKey (claim : Driver.ClaimId) : Driver.InstanceKey :=
  ⟨claim.key.slice, .lcb, claim.key.route⟩

/-- The instance key a receipt's claim selects on the LCB backend. -/
def lcbKey (r : Receipt) : Driver.InstanceKey :=
  claimKey r.certificate.claim

/-- **The checked term.** Decode the receipt file within the limit, select the recorded claim's
instance at the LCB profile the recorded profile selects, rerun it on the source with the parse
taken from the certified sparse engine (`Driver.KernelEval.carriersSparse`: the registered parser
is impractical to evaluate in the kernel, and the two agree, `KernelEval.carriers_of_sparse`),
assemble the body on the verified path (`kernelBody`) and check (`Checks`). -/
def check (registry : ClaimRegistry) (i : Inputs) : Bool :=
  match Records.receiptFile.readWithin Codecs.receiptLimit i.receipt with
  | none => false
  | some r =>
    match Driver.selectClaim registry (lcbKey r)
        ⟨Premises.RegistryLCBProfile r.certificate.profile, rfl⟩ r.certificate.claim with
    | .error _ => false
    | .ok sel =>
      match Driver.KernelEval.carriersSparse (sel.inst.passes sel.profile) (lcbKey r).route
          (i.input.stageSourceFor (lcbKey r).slice) with
      | some (.ok c) =>
        kernelBody r.certificate.loweringPath c.output i.bodyAssemblyFile &&
          @decide _ (Checks.decidable i r c.bir c.output)
      | _ => false

/-- A passing check decodes a receipt, selects its claim and runs the instance, and the checks
hold of exactly that run. -/
theorem check_sound {registry : ClaimRegistry} {i : Inputs} (passed : check registry i = true) :
    ∃ r, Records.receiptFile.readWithin Codecs.receiptLimit i.receipt = some r ∧
    ∃ sel, Driver.selectClaim registry (lcbKey r)
        ⟨Premises.RegistryLCBProfile r.certificate.profile, rfl⟩ r.certificate.claim = .ok sel ∧
    ∃ bir output, InstanceRunAt sel.inst sel.profile i.input bir output ∧
      KernelBody r.certificate.loweringPath output i.bodyAssemblyFile ∧ Checks i r bir output := by
  unfold check at passed
  split at passed
  · cases passed
  · rename_i r decoded
    split at passed
    · cases passed
    · rename_i sel selected
      split at passed
      · rename_i c ran
        obtain ⟨body, checks⟩ := Bool.and_eq_true_iff.mp passed
        exact ⟨r, decoded, sel, selected, c.bir, c.output,
          ⟨c, Driver.KernelEval.carriers_of_sparse ran, rfl, rfl⟩, kernelBody_sound body,
          @of_decide_eq_true _ (Checks.decidable i r c.bir c.output) checks⟩
      · cases passed

/-- The replay context is the term's inputs: its compiler and specification digests are the
identity of the library the kernel checks in, and its replay commands and execution-trust list are
the ones the verifier handed the term (`P_replay_identity`, a premise of the replay environment). -/
def IdentityOf (ctx : ReplayContext) (i : Inputs) : Prop :=
  Digest.sha .compiler ctx.compiler = some i.compiler ∧ Digest.sha .spec ctx.spec = some i.spec ∧
  ctx.commands = i.commands ∧ ctx.executionTrust = i.executionTrust

/-- The verifier read the published build: the `lcb_body.s` and `lcb_rt.s` bytes it handed the
term are the build's body and runtime assembly (`P_lean_runtime`, file reading), and the native
digests are `Digest.sha` of the build's objects and link inputs and of the published executable
`exe` (`P_lean_runtime` with `P_lean_compiler`, compiled hashing). -/
def ReadsBuild (i : Inputs) (build : Premises.RegistryLCBBuild) (exe : ByteArray) : Prop :=
  build.bodyAssembly = i.bodyAssemblyFile ∧ build.runtimeAssembly = i.runtimeAssemblyFile ∧
  Digest.sha .objectFile build.bodyObject = some i.native.bodyObject ∧
  Digest.sha .objectFile build.runtimeObject = some i.native.runtimeObject ∧
  build.linkInputs.mapM (Digest.sha .linkInput) = some i.native.linkInputs ∧
  Digest.sha .executable exe = some i.native.executable

/-- The build's pinned backend revision and compiler identity (the first two conjuncts of the
native handoff, `Premises.RegistryLCBHandoffs`). -/
def RevisionOf (build : Premises.RegistryLCBBuild) : Prop :=
  pinnedLCBRevision = some build.revision ∧
  build.compilerIdentity = LeanCompilerBackend.Verified.compilerBuildIdentity

/-- **The checks give the receipt's and the certificate's envelopes** at every replay context the
inputs identify and every native build the verifier read: the receipt envelope
(`ReceiptEnvelope`), the certificate's envelope (`PreLinkEnvelope`), the evidence graph
(`ReceiptGraphChecks`), the ordered link inputs and the project binding. -/
theorem Checks.envelope {i : Inputs} {r : Receipt} {slice : ConcreteSpec.StageInterface.Slice}
    {profile : Interfaces.Profile} {bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice) profile}
    {output : Interfaces.LCBInput profile}
    (checks : Checks i r bir output) {ctx : ReplayContext} (identity : IdentityOf ctx i)
    {build : Premises.RegistryLCBBuild} {exe : ByteArray} (reads : ReadsBuild i build exe)
    (revision : RevisionOf build) :
    ReceiptEnvelope ctx exe r ∧
    PreLinkEnvelope ctx i.input r.certificate bir output build ∧
    ReceiptGraphChecks r ∧
    build.linkInputs.mapM (Digest.sha .linkInput) = some r.certificate.orderedLinkInputs ∧
    ProjectMatches i.manifest r.certificate.identity.manifest r.certificate.identity.languageRules
      r.certificate.profile.maxSSAWork := by
  obtain ⟨format, executable, commands, trust, graph, certificate, source, path, compiler, spec, project,
    lowering, birDigest, inputs, links⟩ := checks
  obtain ⟨compilerId, specId, ctxCommands, ctxTrust⟩ := identity
  obtain ⟨bodyFile, runtimeFile, bodyObject, runtimeObject, linkInputs, exeDigest⟩ := reads
  refine ⟨⟨format, executable ▸ exeDigest, certificate, commands.trans ctxCommands.symm,
      trust.trans ctxTrust.symm⟩,
    ⟨format, ⟨source, path, compiler ▸ compilerId, spec ▸ specId⟩, lowering, birDigest, ?_⟩,
    graph, links ▸ linkInputs, project⟩
  unfold RegistryInputsMatch
  revert inputs
  cases r.certificate.inputs with
  | llvm _ => intro inputs; exact inputs.elim
  | lcb l =>
    rintro ⟨rev, compilerIdentity, function, job, sites, runtimeInput, _, _, bodyDigest, runtimeDigest,
      bodyObj, runtimeObj⟩
    exact ⟨Option.some.inj (rev.symm.trans revision.1), compilerIdentity.trans revision.2.symm,
      function, job, sites, runtimeInput, bodyFile ▸ bodyDigest, runtimeFile ▸ runtimeDigest,
      bodyObj ▸ bodyObject, runtimeObj ▸ runtimeObject⟩

/-- **Replay soundness.** A passing check decodes the receipt file to a receipt within the limit
whose recorded claim selects an instance (`Driver.selectClaim`); that instance's run at the
recorded profile gives the only carriers it can bind (`InstanceRunAt`), the run's claim is the
receipt's, and on the verified LCB path the published body is the kernel's assembly of the run's
output (`KernelBody`); and, at every replay context the inputs identify and every native build the
verifier read with its pinned revision, the receipt passes the receipt envelope, the certificate's
envelope, the evidence graph, the ordered link inputs and the project binding. -/
theorem sound {registry : ClaimRegistry} {i : Inputs} (passed : check registry i = true) :
    ∃ r, Records.receiptFile.readWithin Codecs.receiptLimit i.receipt = some r ∧
    ∃ sel, Driver.selectClaim registry (lcbKey r)
        ⟨Premises.RegistryLCBProfile r.certificate.profile, rfl⟩ r.certificate.claim = .ok sel ∧
    ∃ bir output, InstanceRunAt sel.inst sel.profile i.input bir output ∧
      r.certificate.claim = sel.claim ∧
      KernelBody r.certificate.loweringPath output i.bodyAssemblyFile ∧
      ∀ (ctx : ReplayContext), IdentityOf ctx i →
      ∀ (build : Premises.RegistryLCBBuild) (exe : ByteArray), ReadsBuild i build exe → RevisionOf build →
        ReceiptEnvelope ctx exe r ∧
        PreLinkEnvelope ctx i.input r.certificate bir output build ∧
        ReceiptGraphChecks r ∧
        build.linkInputs.mapM (Digest.sha .linkInput) = some r.certificate.orderedLinkInputs ∧
        ProjectMatches i.manifest r.certificate.identity.manifest r.certificate.identity.languageRules
          r.certificate.profile.maxSSAWork := by
  obtain ⟨r, decoded, sel, selected, bir, output, ran, body, checks⟩ := check_sound passed
  exact ⟨r, decoded, sel, selected, bir, output, ran, (Driver.selectClaim_ok selected).2.2.1.symm, body,
    fun _ identity _ _ reads revision => checks.envelope identity reads revision⟩

end Concrete.Evidence.Replay
