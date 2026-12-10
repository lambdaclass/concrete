import Concrete.Certificate

/-!
# Kernel replay of receipts and refusal certificates (R-0743 step 7d.4)

`Replay.check`, `Replay.checkLLVM` and `Replay.checkRefusal` are the closed Boolean terms
`concrete verify` asks the kernel to evaluate (the design, and what stays outside the terms, is in
`Concrete.Evidence.Codecs`, "Kernel replay"): for an LCB receipt, an LLVM receipt and a refusal
certificate. Each decodes the record file within the record limits (`Records.within`), selects the
instance of the slice and route the verifier asks for, reruns it on the source (the parse through
the certified sparse engine) and checks every digest it can recompute by the kernel-evaluable
route `Digest.shaList` (equal to `Digest.sha`, `Digest.shaList_eq`).

**What the kernel re-derives (owner decision 2026-12-09, round-5 brief of step 7d.4).** The BIR
carrier, the LCB function, job, trap table and runtime input, and the two LLVM modules as written
(`LLVMInput.bytesAt`) are re-derived by the kernel from the source, and on the verified LCB path
(`aarch64-macos`) so is `lcb_body.s`; so is a refusal, at its recorded stage and profile. What the
checks conclude of them does not rest on `P_lean_compiler`. The kernel also hashes the published
`lcb_body.s` and `lcb_rt.s` itself. Two LCB outputs are not re-derived, because the kernel does
not evaluate the pinned backend's code that produces them (measured in round 5 on the answer
program: the compatibility emitter's assembly on `x86_64-linux` does not reduce, and the runtime
lowering, `Native.lowerRuntime`, ran 132 s and 24 GB without reducing): the body on the
compatibility path and `lcb_rt.s` on every target. They stay bound by their recorded digests and
the native handoff (`Premises.RegistryLCBHandoffs`, `Native.lcb_runtimeLowered`), that is under
`P_lean_compiler` at build time.

**What a passing check establishes** (`sound`, `soundLLVM`, `soundRefusal`). The decoded record,
the selection at the verifier's slice and route, that the record attests nothing the format has no
checker for (`Attested` for receipts: a driver-attested image and no certificate evidence node;
for a refusal, a graph that is exactly the one kernel-checked node of the replayed refusal,
`refusalGraph`), and then the registered checks of
`Concrete.Certificate` against every replay context the environment identifies (`IdentityOf`,
`P_replay_identity`) and every native build whose published files the verifier read
(`ReadsBuild`, `ReadsLLVMBuild`: file reads, `P_lean_runtime`, and compiled hashing of the native
objects, link inputs and executable, `P_lean_runtime` with `P_lean_compiler`), with the LCB
build's pinned revision and compiler identity (`RevisionOf`, the native build's record):

* LCB: `KernelBody`, and `RegistryReceiptChecks` for every native tools and note format under
  which the certificate passes `PreLinkToolsMatch` and `NoteMatches`, the two conjuncts that name
  the native tools and the note format and stay premises of the native handoff;
* LLVM: `ReceiptEnvelope`, `ReceiptGraphChecks`, and `RegistryLLVMPreLinkChecks` whenever the
  certificate's tool pins pass `ToolPinsMatch` (a premise of the native handoff);
* refusal: the replayed refusal (`RegistryRefusalAt`) and `RegistryRefusalChecks` for every
  evidence reader that reads the recorded refusal evidence digest as that replay.
-/

namespace Concrete.Evidence.Replay

open Concrete.Certificate Concrete.ImageTheorem
open Concrete.Evidence.Wire (Canonical)

/-- The replay environment the verifier hands every checked term: the compiler and specification
digests of the verifying library, and the replay commands and execution-trust list. A library
cannot contain its own digest, so these are inputs; that they are the identity and environment of
the library whose kernel checks the term is `P_replay_identity` (`IdentityOf`). -/
structure Environment where
  compiler : Digest .compiler
  spec : Digest .spec
  commands : List ReplayCommand
  executionTrust : List String

/-- The replay context is the environment: its compiler and specification digests are the
identity of the library the kernel checks in, and its replay commands and execution-trust list are
the ones the verifier handed the term (`P_replay_identity`, a premise of the replay environment). -/
def IdentityOf (ctx : ReplayContext) (env : Environment) : Prop :=
  Digest.sha .compiler ctx.compiler = some env.compiler ∧ Digest.sha .spec ctx.spec = some env.spec ∧
  ctx.commands = env.commands ∧ ctx.executionTrust = env.executionTrust

/-- What the term checks of a recorded build identity: the source digest and path against the
loaded source, and the compiler and specification digests against the environment. -/
def IdentityChecks (env : Environment) (input : Stages.Input) (identity : BuildIdentity) : Prop :=
  Digest.shaList .source input.source.data.toList = some identity.source ∧
  identity.sourcePath = input.path ∧ identity.compiler = env.compiler ∧ identity.spec = env.spec

instance (env : Environment) (input : Stages.Input) (identity : BuildIdentity) :
    Decidable (IdentityChecks env input identity) := inferInstanceAs (Decidable (_ ∧ _))

theorem IdentityChecks.matches {env : Environment} {input : Stages.Input} {identity : BuildIdentity}
    (checks : IdentityChecks env input identity) {ctx : ReplayContext} (env_id : IdentityOf ctx env) :
    IdentityMatches ctx input identity := by
  obtain ⟨source, path, compiler, spec⟩ := checks
  exact ⟨Digest.shaList_bytes .source _ ▸ source, path, compiler ▸ env_id.1, spec ▸ env_id.2.1⟩

/-- The evidence digest Slice 0 records for a claim's correspondence evidence (the LCB adapter and
profile, the LLVM print): the digest of the canonical encoding of the claim, whose root statement
the library proves for every run of the registered instance (`Driver.run_refines`). Slice 0 has
no per-build witness; per-edge evidence (R-0582, ISS-0157) replaces this under a new format. -/
def claimEvidence (claim : Driver.ClaimId) : Option (Digest .evidence) :=
  Digest.shaList .evidence (Canonical.encode claim)

/-- The receipt envelope the term checks: the claim's format is the library's record format, the
executable digest is the verifier's, the certificate digest is that of the certificate's canonical
encoding, and the replay commands and execution-trust list are the environment's. -/
def EnvelopeChecks (env : Environment) (executable : Digest .executable) (r : Receipt) : Prop :=
  r.certificate.claim.format = Evidence.Records.format ∧ r.executable = executable ∧
  Digest.shaList .preLinkCertificate (Canonical.encode r.certificate) = some r.certificateDigest ∧
  r.replay = env.commands ∧ r.executionTrust = env.executionTrust

instance (env : Environment) (executable : Digest .executable) (r : Receipt) :
    Decidable (EnvelopeChecks env executable r) := inferInstanceAs (Decidable (_ ∧ _))

theorem EnvelopeChecks.envelope {env : Environment} {executable : Digest .executable} {r : Receipt}
    (checks : EnvelopeChecks env executable r) {ctx : ReplayContext} (env_id : IdentityOf ctx env)
    {exe : ByteArray} (hashed : Digest.sha .executable exe = some executable) :
    ReceiptEnvelope ctx exe r := by
  obtain ⟨format, rfl, certificate, commands, trust⟩ := checks
  exact ⟨format, hashed, Digest.shaList_eq .preLinkCertificate _ ▸ certificate,
    commands.trans env_id.2.2.1.symm, trust.trans env_id.2.2.2.symm⟩

/-- **What the record format attests.** The library's record format (`Evidence.Records.format`, the
only one) records no per-build witness: a receipt's image is driver-attested and its certificate
records no evidence node of its own. A checked term accepts nothing else, on every slice, since it
has no checker for anything else: an image-validation binding (`ImageBinding.imageValidated`, with
the image claim's smaller set of open premises) or a certificate node carrying kernel-checked
evidence would be accepted unexamined. `GraphChecks` stays general; per-edge evidence (R-0582, and
the Slice 1 SSA pass node, an obligation `.bir` depends on) comes with a new format and the checks
that read it. -/
def Attested (r : Receipt) : Prop :=
  r.binding = .driverAttested ∧ r.certificate.evidenceGraph = []

instance (r : Receipt) : Decidable (Attested r) := inferInstanceAs (Decidable (_ ∧ _))

/-! ## LCB receipts -/

/-- The digests of the files only the native tools produce on the LCB path, computed outside the
term by the verifier's compiled `Digest.sha` over the published files (`lcb_body.o`, `lcb_rt.o`,
the pinned link inputs in link order, the executable). -/
structure NativeDigests where
  bodyObject : Digest .objectFile
  runtimeObject : Digest .objectFile
  linkInputs : List (Digest .linkInput)
  executable : Digest .executable

/-- What the verifier hands the LCB term besides the receipt: the slice and route of the claim it
verifies, the loaded source, the root manifest's bytes (`none` in single-file mode), the published
`lcb_body.s` and `lcb_rt.s`, the replay environment and the native file digests. A build hands the
producer the same values (`Produce.lcbReceipt`). -/
structure BuildInputs where
  slice : ConcreteSpec.StageInterface.Slice
  route : Interfaces.Route
  input : Stages.Input
  manifest : Option ByteArray
  bodyAssemblyFile : ByteArray
  runtimeAssemblyFile : ByteArray
  env : Environment
  native : NativeDigests

/-- What the verifier hands the LCB term: the build's inputs and the receipt file's bytes. -/
structure Inputs extends BuildInputs where
  receipt : List UInt8

/-- The instance key the LCB term selects: the verifier's slice and route on the LCB backend. -/
def BuildInputs.key (i : BuildInputs) : Driver.InstanceKey := ⟨i.slice, .lcb, i.route⟩

/-- The LCB inputs a certificate records: those the kernel recomputes from the run's `output`, the
digests of the published body and runtime assembly the kernel hashes, the claim's evidence digest,
and the native digests the verifier computed. -/
def LCBInputsAt (i : BuildInputs) (claim : Driver.ClaimId) {profile : Interfaces.Profile}
    (output : Interfaces.LCBInput profile) : BackendInputs → Prop
  | .lcb l =>
    pinnedLCBRevision = some l.revision ∧
    l.compilerIdentity = LeanCompilerBackend.Verified.compilerBuildIdentity ∧
    Digest.shaList .lcbFunction (Canonical.encode output.body) = some l.function ∧
    Digest.shaList .lcbJob (Canonical.encode (Backend.LCBJob.lcbFunctionJob output.body)) = some l.job ∧
    Digest.shaList .siteTable (Canonical.encode output.sites) = some l.siteTable ∧
    Digest.shaList .runtimeInput output.runtimeInput.data.toList = some l.runtimeInput ∧
    claimEvidence claim = some l.checkedAdapter ∧ claimEvidence claim = some l.checkedProfile ∧
    Digest.shaList .assembly i.bodyAssemblyFile.data.toList = some l.bodyAssembly ∧
    Digest.shaList .assembly i.runtimeAssemblyFile.data.toList = some l.runtimeAssembly ∧
    l.bodyObject = i.native.bodyObject ∧ l.runtimeObject = i.native.runtimeObject
  | .llvm _ => False

instance (i : BuildInputs) (claim : Driver.ClaimId) {profile : Interfaces.Profile}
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

/-- `KernelBody`, decided: the kernel assembles only on the verified path, and compares the bytes
as lists (the kernel evaluates `ByteArray` equality slowly: 26 s on the answer program's 733-byte
body, measured in round 6, against 0.3 s for the lists). -/
def kernelBody (path : LoweringPath) {profile : Interfaces.Profile} (output : Interfaces.LCBInput profile)
    (file : ByteArray) : Bool :=
  match path with
  | .lcbVerified =>
    match Backend.EmitLCB.assemble output with
    | .ok assembly => decide (file.data.toList = assembly.toUTF8.data.toList)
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
    exact ⟨assembly, rfl, ByteArray.ext (Array.toList_inj.mp (of_decide_eq_true passed))⟩

/-- What the LCB term checks of a decoded receipt `r` against the run's BIR carrier `bir` and its
output `output`, besides `KernelBody`. -/
def Checks (i : BuildInputs) (r : Receipt) {slice : ConcreteSpec.StageInterface.Slice}
    {profile : Interfaces.Profile} (bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice) profile)
    (output : Interfaces.LCBInput profile) : Prop :=
  EnvelopeChecks i.env i.native.executable r ∧
  Attested r ∧
  ReceiptGraphChecks r ∧
  IdentityChecks i.env i.input r.certificate.identity ∧
  ProjectMatches i.manifest r.certificate.identity.manifest r.certificate.identity.languageRules
    r.certificate.profile.maxSSAWork ∧
  r.certificate.loweringPath = lcbPath r.certificate.profile.target ∧
  Digest.shaList .bir (Canonical.encode bir) = some r.certificate.bir ∧
  LCBInputsAt i r.certificate.claim output r.certificate.inputs ∧
  r.certificate.orderedLinkInputs = i.native.linkInputs

instance Checks.decidable (i : BuildInputs) (r : Receipt) {slice : ConcreteSpec.StageInterface.Slice}
    {profile : Interfaces.Profile} (bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice) profile)
    (output : Interfaces.LCBInput profile) : Decidable (Checks i r bir output) :=
  inferInstanceAs (Decidable (_ ∧ _))

/-- **The LCB term.** Decode the receipt file within the record limits, select the verifier's
slice and route at the LCB profile the recorded profile selects, with the recorded claim, rerun the
instance on the source with the parse taken from the certified sparse engine
(`Driver.KernelEval.carriersSparse`: the registered parser is impractical to evaluate in the
kernel, and the two agree, `KernelEval.carriers_of_sparse`), assemble the body on the verified
path (`kernelBody`) and check (`Checks`). -/
def check (registry : ClaimRegistry) (i : Inputs) : Bool :=
  match Records.receiptFile.readBounded Records.within i.receipt with
  | none => false
  | some r =>
    match Driver.selectClaim registry i.key
        ⟨Premises.RegistryLCBProfile r.certificate.profile, rfl⟩ r.certificate.claim with
    | .error _ => false
    | .ok sel =>
      match Driver.KernelEval.carriersSparse (sel.inst.passes sel.profile) i.route
          (i.input.stageSourceFor i.slice) with
      | some (.ok c) =>
        kernelBody r.certificate.loweringPath c.output i.bodyAssemblyFile &&
          @decide _ (Checks.decidable i.toBuildInputs r c.bir c.output)
      | _ => false

/-- A passing check decodes a receipt, selects its claim at the verifier's key and runs the
instance, and the checks hold of exactly that run. -/
theorem check_sound {registry : ClaimRegistry} {i : Inputs} (passed : check registry i = true) :
    ∃ r, Records.receiptFile.readBounded Records.within i.receipt = some r ∧
    ∃ sel, Driver.selectClaim registry i.key
        ⟨Premises.RegistryLCBProfile r.certificate.profile, rfl⟩ r.certificate.claim = .ok sel ∧
    ∃ bir output, InstanceRunAt sel.inst sel.profile i.input bir output ∧
      KernelBody r.certificate.loweringPath output i.bodyAssemblyFile ∧
      Checks i.toBuildInputs r bir output := by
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
          @of_decide_eq_true _ (Checks.decidable i.toBuildInputs r c.bir c.output) checks⟩
      · cases passed

/-- The verifier read the published LCB build: the `lcb_body.s` and `lcb_rt.s` bytes it handed
the term are the build's body and runtime assembly (`P_lean_runtime`, file reading), and the
native digests are `Digest.sha` of the build's objects and link inputs and of the published
executable `exe` (`P_lean_runtime` with `P_lean_compiler`, compiled hashing). -/
def ReadsBuild (i : BuildInputs) (build : Premises.RegistryLCBBuild) (exe : ByteArray) : Prop :=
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

/-- **The checks give every conjunct of `RegistryReceiptChecks` but the native tools' and the
note's** at every replay context the environment identifies and every native build the verifier
read: with the tool handoff (`PreLinkToolsMatch`) and the note (`NoteMatches`) of the native
build, the receipt passes `RegistryReceiptChecks`. -/
theorem Checks.registry {i : BuildInputs} {r : Receipt}
    {sel : ClaimSelection ⟨i.slice, .lcb, i.route⟩ ⟨Premises.RegistryLCBProfile r.certificate.profile, rfl⟩}
    {bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage i.slice)
      (Premises.RegistryLCBProfile r.certificate.profile)}
    {output : Interfaces.LCBInput (Premises.RegistryLCBProfile r.certificate.profile)}
    (checks : Checks i r bir output) (ran : InstanceRunAt sel.inst sel.profile i.input bir output)
    (claim : r.certificate.claim = sel.claim)
    {ctx : ReplayContext} (env_id : IdentityOf ctx i.env)
    {build : Premises.RegistryLCBBuild} {exe : ByteArray} (reads : ReadsBuild i build exe)
    (revision : RevisionOf build) {tools : NativeTools} {format : NoteFormat}
    (handoff : PreLinkToolsMatch ctx tools r.certificate output build)
    (note : NoteMatches format r.certificate r.certificateDigest .lcb build.image exe r.note) :
    RegistryReceiptChecks ctx tools format i.input i.manifest r sel bir output build exe := by
  obtain ⟨envelope, _, graph, identity, project, lowering, birDigest, inputs, links⟩ := checks
  obtain ⟨bodyFile, runtimeFile, bodyObject, runtimeObject, linkInputs, exeDigest⟩ := reads
  refine ⟨envelope.envelope env_id exeDigest,
    ⟨envelope.1, identity.matches env_id, lowering, Digest.shaList_eq .bir _ ▸ birDigest, ?_⟩,
    handoff, note, graph, ran, project, claim⟩
  unfold RegistryInputsMatch
  revert inputs
  cases r.certificate.inputs with
  | llvm _ => intro inputs; exact inputs.elim
  | lcb l =>
    rintro ⟨rev, compilerIdentity, function, job, sites, runtimeInput, _, _, bodyDigest, runtimeDigest,
      bodyObj, runtimeObj⟩
    exact ⟨Option.some.inj (rev.symm.trans revision.1), compilerIdentity.trans revision.2.symm,
      Digest.shaList_eq .lcbFunction _ ▸ function, Digest.shaList_eq .lcbJob _ ▸ job,
      Digest.shaList_eq .siteTable _ ▸ sites, Digest.shaList_bytes .runtimeInput _ ▸ runtimeInput,
      bodyFile ▸ Digest.shaList_bytes .assembly _ ▸ bodyDigest,
      runtimeFile ▸ Digest.shaList_bytes .assembly _ ▸ runtimeDigest,
      bodyObj ▸ bodyObject, runtimeObj ▸ runtimeObject⟩

/-- **LCB replay soundness.** A passing check decodes the receipt file within the record limits to
a receipt whose recorded claim selects an instance at the verifier's slice and route
(`Driver.selectClaim`); that instance's run at the recorded profile gives a BIR carrier and output,
on the verified LCB path the published body is the kernel's assembly of that output
(`KernelBody`), and at every replay context the environment identifies, every native build the
verifier read with its pinned revision, and every native tools and note format under which the
certificate passes the tool handoff and the note, the receipt passes `RegistryReceiptChecks` at
that selection, run and build. -/
theorem sound {registry : ClaimRegistry} {i : Inputs} (passed : check registry i = true) :
    ∃ r, Records.receiptFile.readBounded Records.within i.receipt = some r ∧
    ∃ sel, Driver.selectClaim registry i.key
        ⟨Premises.RegistryLCBProfile r.certificate.profile, rfl⟩ r.certificate.claim = .ok sel ∧
    Attested r ∧
    ∃ bir output, KernelBody r.certificate.loweringPath output i.bodyAssemblyFile ∧
      ∀ (ctx : ReplayContext), IdentityOf ctx i.env →
      ∀ (build : Premises.RegistryLCBBuild) (exe : ByteArray), ReadsBuild i.toBuildInputs build exe →
        RevisionOf build →
      ∀ (tools : NativeTools) (format : NoteFormat),
        PreLinkToolsMatch ctx tools r.certificate output build →
        NoteMatches format r.certificate r.certificateDigest .lcb build.image exe r.note →
        RegistryReceiptChecks ctx tools format i.input i.manifest r sel bir output build exe := by
  obtain ⟨r, decoded, sel, selected, bir, output, ran, body, checks⟩ := check_sound passed
  exact ⟨r, decoded, sel, selected, checks.2.1, bir, output, body,
    fun _ env_id _ _ reads revision _ _ handoff note =>
      checks.registry ran (Driver.selectClaim_ok selected).2.2.1.symm env_id reads revision handoff note⟩

/-! ## LLVM receipts -/

/-- The digests of the files only the native tools produce on the LLVM path, computed outside the
term by the verifier's compiled `Digest.sha` (the component and launcher objects, the pinned link
inputs in link order, the executable). -/
structure LLVMNativeDigests where
  componentObject : Digest .objectFile
  launcherObject : Digest .objectFile
  linkInputs : List (Digest .linkInput)
  executable : Digest .executable

/-- What the verifier hands the LLVM term besides the receipt: the slice and route of the claim it
verifies, the loaded source, the root manifest's bytes, the replay environment and the native file
digests. The two modules are not inputs: the kernel renders them from the run. -/
structure LLVMBuildInputs where
  slice : ConcreteSpec.StageInterface.Slice
  route : Interfaces.Route
  input : Stages.Input
  manifest : Option ByteArray
  env : Environment
  native : LLVMNativeDigests

/-- What the verifier hands the LLVM term: the build's inputs and the receipt file's bytes. -/
structure LLVMInputs extends LLVMBuildInputs where
  receipt : List UInt8

/-- The instance key the LLVM term selects. -/
def LLVMBuildInputs.key (i : LLVMBuildInputs) : Driver.InstanceKey := ⟨i.slice, .llvm, i.route⟩

/-- The LLVM inputs a certificate records: the digests of the two modules the kernel renders from
the run's output (`LLVMInput.bytesAt`), the claim's evidence digest for the print correspondence,
and the object digests the verifier computed. -/
def LLVMInputsAt (i : LLVMBuildInputs) (claim : Driver.ClaimId) {profile : Interfaces.Profile}
    (output : Interfaces.LLVMInput profile) : BackendInputs → Prop
  | .llvm l =>
    Digest.shaList .llvmModule (output.bytesAt .component).data.toList = some l.componentModule ∧
    Digest.shaList .llvmModule (output.bytesAt .launcher).data.toList = some l.launcherModule ∧
    claimEvidence claim = some l.checkedCorrespondence ∧
    l.componentObject = i.native.componentObject ∧ l.launcherObject = i.native.launcherObject
  | .lcb _ => False

instance (i : LLVMBuildInputs) (claim : Driver.ClaimId) {profile : Interfaces.Profile}
    (output : Interfaces.LLVMInput profile) (inputs : BackendInputs) :
    Decidable (LLVMInputsAt i claim output inputs) :=
  match inputs with
  | .llvm _ => inferInstanceAs (Decidable (_ ∧ _))
  | .lcb _ => inferInstanceAs (Decidable False)

/-- What the LLVM term checks of a decoded receipt `r` against the run's BIR carrier and output. -/
def LLVMChecks (i : LLVMBuildInputs) (r : Receipt) {slice : ConcreteSpec.StageInterface.Slice}
    {profile : Interfaces.Profile} (bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice) profile)
    (output : Interfaces.LLVMInput profile) : Prop :=
  EnvelopeChecks i.env i.native.executable r ∧
  Attested r ∧
  ReceiptGraphChecks r ∧
  IdentityChecks i.env i.input r.certificate.identity ∧
  ProjectMatches i.manifest r.certificate.identity.manifest r.certificate.identity.languageRules
    r.certificate.profile.maxSSAWork ∧
  r.certificate.loweringPath = .llvm ∧
  Digest.shaList .bir (Canonical.encode bir) = some r.certificate.bir ∧
  LLVMInputsAt i r.certificate.claim output r.certificate.inputs ∧
  r.certificate.orderedLinkInputs = i.native.linkInputs

instance LLVMChecks.decidable (i : LLVMBuildInputs) (r : Receipt) {slice : ConcreteSpec.StageInterface.Slice}
    {profile : Interfaces.Profile} (bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice) profile)
    (output : Interfaces.LLVMInput profile) : Decidable (LLVMChecks i r bir output) :=
  inferInstanceAs (Decidable (_ ∧ _))

/-- **The LLVM term.** Decode the receipt file within the record limits, select the verifier's
slice and route at the LLVM profile the recorded profile selects, rerun the instance on the source
through the sparse parse, and check (`LLVMChecks`). -/
def checkLLVM (registry : ClaimRegistry) (i : LLVMInputs) : Bool :=
  match Records.receiptFile.readBounded Records.within i.receipt with
  | none => false
  | some r =>
    match Driver.selectClaim registry i.key
        ⟨Premises.RegistryLLVMProfile r.certificate.profile, rfl⟩ r.certificate.claim with
    | .error _ => false
    | .ok sel =>
      match Driver.KernelEval.carriersSparse (sel.inst.passes sel.profile) i.route
          (i.input.stageSourceFor i.slice) with
      | some (.ok c) => @decide _ (LLVMChecks.decidable i.toLLVMBuildInputs r c.bir c.output)
      | _ => false

theorem checkLLVM_sound {registry : ClaimRegistry} {i : LLVMInputs} (passed : checkLLVM registry i = true) :
    ∃ r, Records.receiptFile.readBounded Records.within i.receipt = some r ∧
    ∃ sel, Driver.selectClaim registry i.key
        ⟨Premises.RegistryLLVMProfile r.certificate.profile, rfl⟩ r.certificate.claim = .ok sel ∧
    ∃ bir output, InstanceRunAt sel.inst sel.profile i.input bir output ∧
      LLVMChecks i.toLLVMBuildInputs r bir output := by
  unfold checkLLVM at passed
  split at passed
  · cases passed
  · rename_i r decoded
    split at passed
    · cases passed
    · rename_i sel selected
      split at passed
      · rename_i c ran
        exact ⟨r, decoded, sel, selected, c.bir, c.output,
          ⟨c, Driver.KernelEval.carriers_of_sparse ran, rfl, rfl⟩,
          @of_decide_eq_true _ (LLVMChecks.decidable i.toLLVMBuildInputs r c.bir c.output) passed⟩
      · cases passed

/-- The verifier read the published LLVM build: the native digests are `Digest.sha` of the build's
objects and link inputs and of the published executable `exe` (`P_lean_runtime` with
`P_lean_compiler`, compiled hashing). -/
def ReadsLLVMBuild (i : LLVMBuildInputs) (build : Premises.RegistryLLVMBuild) (exe : ByteArray) : Prop :=
  Digest.sha .objectFile build.componentObject = some i.native.componentObject ∧
  Digest.sha .objectFile build.launcherObject = some i.native.launcherObject ∧
  build.linkInputs.mapM (Digest.sha .linkInput) = some i.native.linkInputs ∧
  Digest.sha .executable exe = some i.native.executable

/-- **LLVM replay soundness.** A passing check decodes the receipt file within the record limits
to a receipt whose recorded claim selects an instance at the verifier's slice and route; that
instance's run at the LLVM profile the recorded profile selects gives a BIR carrier and output, and
at every replay context the environment identifies and every native build the verifier read, the
receipt passes the receipt envelope and the evidence graph, and its certificate passes
`RegistryLLVMPreLinkChecks` whenever its tool pins pass `ToolPinsMatch`. -/
theorem soundLLVM {registry : ClaimRegistry} {i : LLVMInputs} (passed : checkLLVM registry i = true) :
    ∃ r, Records.receiptFile.readBounded Records.within i.receipt = some r ∧
    ∃ sel, Driver.selectClaim registry i.key
        ⟨Premises.RegistryLLVMProfile r.certificate.profile, rfl⟩ r.certificate.claim = .ok sel ∧
    Attested r ∧
    ∃ bir output,
      ∀ (ctx : ReplayContext), IdentityOf ctx i.env →
      ∀ (build : Premises.RegistryLLVMBuild) (exe : ByteArray), ReadsLLVMBuild i.toLLVMBuildInputs build exe →
        ReceiptEnvelope ctx exe r ∧ ReceiptGraphChecks r ∧
        (ToolPinsMatch ctx r.certificate →
          RegistryLLVMPreLinkChecks ctx i.input i.manifest r.certificate sel bir output build) := by
  obtain ⟨r, decoded, sel, selected, bir, output, ran, checks⟩ := checkLLVM_sound passed
  refine ⟨r, decoded, sel, selected, checks.2.1, bir, output, fun ctx env_id build exe reads => ?_⟩
  obtain ⟨envelope, _, graph, identity, project, lowering, birDigest, inputs, links⟩ := checks
  obtain ⟨componentObject, launcherObject, linkInputs, exeDigest⟩ := reads
  refine ⟨envelope.envelope env_id exeDigest, graph, fun pins =>
    ⟨envelope.1, identity.matches env_id, lowering, Digest.shaList_eq .bir _ ▸ birDigest, ?_, pins,
      links ▸ linkInputs, ran, project, (Driver.selectClaim_ok selected).2.2.1.symm⟩⟩
  unfold RegistryLLVMInputsMatch
  revert inputs
  cases r.certificate.inputs with
  | lcb _ => intro inputs; exact inputs.elim
  | llvm l =>
    rintro ⟨component, launcher, _, componentObj, launcherObj⟩
    exact ⟨Digest.shaList_bytes .llvmModule _ ▸ component, Digest.shaList_bytes .llvmModule _ ▸ launcher,
      componentObj ▸ componentObject, launcherObj ▸ launcherObject⟩

/-! ## Refusal certificates -/

/-- What the verifier hands the refusal term besides the certificate: the loaded source, the root
manifest's bytes and the replay environment. -/
structure RefusalBuildInputs where
  input : Stages.Input
  manifest : Option ByteArray
  env : Environment

/-- What the verifier hands the refusal term: the build's inputs and the refusal certificate file's
bytes. -/
structure RefusalInputs extends RefusalBuildInputs where
  file : List UInt8

/-- The evidence digest a refusal certificate records for its replayed refusal: the digest of the
canonical encoding of the recorded stage and refusal, which the kernel replays. -/
def refusalEvidence (c : RefusalCertificate) : Option (Digest .evidence) :=
  Digest.shaList .evidence (Canonical.encode (c.stage, c.refusal))

/-- The refusal replayed through the sparse parse: at a `shared` stage the source phase refuses
with the refusal; at a target stage the source phase admits and the target phase at the recorded
profile fails at the recorded stage with the refusal (`Driver.KernelEval.phasesSparse`). -/
def replayRefusal (input : Stages.Input) : RefusalStage → Refusal → Bool
  | .shared, refusal =>
    Driver.KernelEval.phasesSparse (Driver.productionProfile .lcb .x86_64Linux Driver.productionSSAWork)
      input.stageSource == some (.error refusal)
  | .target profile stage, refusal =>
    Driver.KernelEval.phasesSparse profile input.stageSource == some (.ok (some (stage, refusal)))

theorem replayRefusal_sound {input : Stages.Input} {stage : RefusalStage} {refusal : Refusal}
    (replayed : replayRefusal input stage refusal = true) : RegistryRefusalAt input stage refusal := by
  cases stage with
  | shared => exact Driver.KernelEval.source_refusal_of_sparse (beq_iff_eq.mp replayed)
  | target profile stage => exact Driver.KernelEval.target_refusal_of_sparse (beq_iff_eq.mp replayed)

instance (manifest : Option ByteArray) (identity : Driver.Project.ManifestIdentity)
    (version : ConcreteSpec.Project.LanguageRulesVersion) (stage : RefusalStage) :
    Decidable (stage.ProjectMatches manifest identity version) :=
  match stage with
  | .shared => inferInstanceAs (Decidable (_ = _))
  | .target _ _ => inferInstanceAs (Decidable (Certificate.ProjectMatches _ _ _ _))

/-- The evidence graph of a refusal certificate whose refusal evidence digest is `d`: one
kernel-checked refusal node. -/
def refusalGraph (d : Digest .evidence) : List EvidenceNode := [⟨0, .refusal, .kernelChecked d, []⟩]

/-- The one-node refusal graph is ordered, has only refusal nodes, and records the kernel-checked
evidence `d` for the refusal. -/
theorem refusalGraph_checks (d : Digest .evidence) :
    OrderedGraph (refusalGraph d) ∧ (∀ node ∈ refusalGraph d, node.obligation = .refusal) ∧
    HasEvidence (refusalGraph d) .refusal (.kernelChecked d) :=
  ⟨by simp [OrderedGraph, refusalGraph], by simp [refusalGraph],
    ⟨_, List.mem_singleton_self _, rfl, rfl⟩⟩

/-- What the refusal term checks of a decoded certificate, besides the replay: the format, the
identity, an evidence graph that is exactly the one kernel-checked node of the replayed refusal (the
record format records no other evidence, as for receipts, `Attested`), and the project. -/
def RefusalChecks (i : RefusalBuildInputs) (c : RefusalCertificate) : Prop :=
  c.schemaVersion = Evidence.Records.format ∧
  IdentityChecks i.env i.input c.identity ∧
  (∃ d, refusalEvidence c = some d ∧ c.evidenceGraph = refusalGraph d) ∧
  c.stage.ProjectMatches i.manifest c.identity.manifest c.identity.languageRules

instance RefusalChecks.decidable (i : RefusalBuildInputs) (c : RefusalCertificate) :
    Decidable (RefusalChecks i c) :=
  match evidence : refusalEvidence c with
  | none => .isFalse (fun ⟨_, _, ⟨_, recorded, _⟩, _⟩ => by rw [evidence] at recorded; cases recorded)
  | some d =>
    decidable_of_iff (c.schemaVersion = Evidence.Records.format ∧ IdentityChecks i.env i.input c.identity ∧
        c.evidenceGraph = refusalGraph d ∧
        c.stage.ProjectMatches i.manifest c.identity.manifest c.identity.languageRules)
      ⟨fun ⟨a, b, g, h⟩ => ⟨a, b, ⟨d, evidence, g⟩, h⟩,
       fun ⟨a, b, ⟨d', same, g⟩, h⟩ =>
        ⟨a, b, by rw [evidence] at same; cases same; exact g, h⟩⟩

/-- **The refusal term.** Decode the refusal certificate file within the record limits, replay the
refusal at its recorded stage and profile (`replayRefusal`) and check (`RefusalChecks`). -/
def checkRefusal (i : RefusalInputs) : Bool :=
  match Records.refusalFile.readBounded Records.within i.file with
  | none => false
  | some c =>
    replayRefusal i.input c.stage c.refusal && @decide _ (RefusalChecks.decidable i.toRefusalBuildInputs c)

/-- **Refusal replay soundness.** A passing check decodes the file within the record limits to a
refusal certificate whose refusal the registered driver gives at the recorded stage and profile
(`RegistryRefusalAt`), and at every replay context the environment identifies, the certificate
passes `RegistryRefusalChecks` for every evidence reader that reads its recorded refusal evidence
digest (`refusalEvidence`) as that replay. -/
theorem soundRefusal {i : RefusalInputs} (passed : checkRefusal i = true) :
    ∃ c, Records.refusalFile.readBounded Records.within i.file = some c ∧
      RegistryRefusalAt i.input c.stage c.refusal ∧
      ∃ d, refusalEvidence c = some d ∧ c.evidenceGraph = refusalGraph d ∧
      ∀ (ctx : ReplayContext), IdentityOf ctx i.env →
      ∀ (read : Digest .evidence → Prop → Prop), read d (RegistryRefusalAt i.input c.stage c.refusal) →
        RegistryRefusalChecks read ctx i.input i.manifest c := by
  unfold checkRefusal at passed
  split at passed
  · cases passed
  · rename_i c decoded
    obtain ⟨replayed, checks⟩ := Bool.and_eq_true_iff.mp passed
    obtain ⟨version, identity, ⟨d, evidence, graph⟩, project⟩ :=
      @of_decide_eq_true _ (RefusalChecks.decidable i.toRefusalBuildInputs c) checks
    obtain ⟨ordered, refusals, node⟩ := refusalGraph_checks d
    have at_ := replayRefusal_sound replayed
    exact ⟨c, decoded, at_, d, evidence, graph, fun _ env_id _ reading =>
      ⟨version, identity.matches env_id, graph ▸ ordered, ⟨d, graph ▸ node, at_, reading⟩,
        graph ▸ refusals, project⟩⟩

end Concrete.Evidence.Replay
