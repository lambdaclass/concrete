import Concrete.Certificate

/-!
# Kernel replay of receipts and refusal certificates (R-0743 step 7d.4)

`Replay.check`, `Replay.checkLLVM` and `Replay.checkRefusal` are closed Boolean terms the kernel can be
asked to evaluate, for an LCB receipt, an LLVM receipt and a refusal certificate (the design, and what stays
outside the terms, is in `Concrete.Evidence.Codecs`, "Kernel replay"). `concrete verify` asks it for the two
receipt terms (inside `Native.Verify.lcb` and `Native.Verify.llvm`). No command reads or writes a refusal
certificate: `Produce.refusal` and `checkRefusal` are library functions, which the controls run. Each term decodes the record file within the record limits (`Records.within`; the guard is
the first conjunct of each term, `check_eq_within`, `checkLLVM_eq_within`,
`checkRefusal_eq_within`) and reruns the recorded build or refusal on the source (the parse through
the certified sparse engine). The two receipt terms select the claim's instance at the slice and
route the verifier names (`RunInputs.key`, `LLVMBuildInputs.key`), compare the recorded target with the
verifier's, and check the digest of every payload they recompute, the expected executable note
among them (`NoteDigestChecks`), by the kernel-evaluable route `Digest.shaList` (equal to
`Digest.sha`, `Digest.shaList_eq`). The refusal term names no slice or route: it replays the
refusal at the stage and profile the certificate records (`replayRefusal`), and checks that the
recorded stage is the one the verifier's backend and target select at the project's effective SSA
work limit (`StageSelected`), a shared stage selecting every backend and target.

**What the kernel re-derives (owner decision 2026-12-09, round-5 brief of step 7d.4).** The BIR
carrier, the LCB function, job, trap table and runtime input, and the two LLVM modules as written
(`LLVMInput.bytesAt`) are re-derived by the kernel from the source, and on the verified LCB path
(`aarch64-macos`) so is `lcb_body.s`. What the checks conclude of them does not rest on
`P_lean_compiler`. The kernel also hashes the published
`lcb_body.s` and `lcb_rt.s` itself. Two LCB outputs are not re-derived, because the kernel does
not evaluate the pinned backend's code that produces them (measured in round 5 on the answer
program: the compatibility emitter's assembly on `x86_64-linux` does not reduce, and the runtime
lowering, `Native.lowerRuntime`, ran 132 s and 24 GB without reducing): the body on the
compatibility path and `lcb_rt.s` on every target. They stay bound by their recorded digests and
the native handoff (`Premises.RegistryLCBHandoffs`, `Native.lcb_runtimeLowered`), that is under
`P_lean_compiler` at build time.

**What a passing check establishes** (`sound`, `soundLLVM`, `soundRefusal`). The decoded record,
and that it attests nothing the format has no checker for (`Attested` for receipts: a
driver-attested image and no certificate evidence node but the Slice 1 SSA-pass node, which the
terms admit against the selected run, `Admits`; for a refusal, a graph that is exactly the
one node of the replayed refusal, compiler-checked, `refusalGraph`). Then the registered checks of
`Concrete.Certificate` against every replay context the environment identifies (`IdentityOf`,
`P_replay_identity`) and every native build whose published files the verifier read
(`ReadsBuild`, `ReadsLLVMBuild`: file reads, `P_lean_runtime`, and compiled hashing of the native
objects and executable, `P_lean_runtime` with `P_lean_compiler`):

* LCB: the selection at the verifier's slice and route, the production profile with its tool pins
  at the LCB plan's roles (`ProductionProfile lcbRoles`), the verifier's target, `KernelBody`, and
  `RegistryReceiptChecks` for every native tools and note format under which the certificate
  passes `PreLinkToolsMatch` and `NotePlaced`. These two name the native tools and the note
  format, and stay premises of the native handoff. The pinned revision and compiler identity the
  registry checks need come from `PreLinkToolsMatch` (`Premises.RegistryLCBHandoffs`). The note
  digest is not among the premises: `NoteMatches` is `NoteDigest`, which the term checks, and
  `NotePlaced`, the note's place in the executable, which only the native tools observe;
* LLVM: the selection at the verifier's slice and route, the production profile with its tool pins
  at the LLVM plan's roles (`ProductionProfile llvmRoles`), the verifier's target, `NoteDigest`,
  `ReceiptEnvelope`, `ReceiptGraphChecks`, the admission of SSA-pass nodes in both graphs
  (`ReceiptSSAPassAdmission`), and `RegistryLLVMPreLinkChecks` whenever the
  certificate's tool pins pass `ToolPinsMatch` (a premise of the native handoff);
* refusal: the replayed refusal (`RegistryRefusalAt`), that it is what `concrete build` refuses at the
  verifier's backend and target and the project's effective limits (`BuildRefuses`: before the stack
  policy, or by the stack policy on the image the verifier is given), and `RegistryRefusalChecks` for
  every evidence reader that reads the recorded refusal evidence digest as that replay.

**A refusal's evidence, and a later kernel evaluation.** A refusal certificate says `compilerChecked` at every
stage, because its producer is compiled code and no kernel ran (`Produce.refusal`). A kernel that later
evaluates `checkRefusal i = true` establishes what `soundRefusal` concludes of `i`, without
`P_lean_compiler`: the refusal is the registered driver's at the recorded stage, and it is what `concrete
build` refuses on those inputs (`BuildRefuses`). It says that of the inputs it was given, at that time. It
does not change the certificate, whose node still records what checked the refusal when it was produced. No
theorem states which replays the kernel can reduce; the controls (`ConcreteChecks.Evidence.ReplayRefusal`,
`ReplayStackPolicy`) have it evaluate, on their programs:

* source-stage refusals (`.shared`), and a target-phase refusal (`.target`, at lowering) of LCB on
  `aarch64-macos`;
* a stack-policy refusal without an image (`.stack` with no digest) of LLVM on `x86_64-linux` and of LCB on
  `aarch64-macos`, whose assembly is the verified path's.

Two kinds are evaluated by compiled code only. A stack-policy refusal of LCB on a Linux target replays the
compatibility emitter's assembly, which the kernel does not reduce (measured on `x86_64-linux`, above). A
stack-policy refusal of a linked image computes the image's stack demand
(`Driver.imageStackDemand`), which the kernel did not reduce either (tried on the `answer` LLVM image).

None of these is a source-level statement. The source-level theorems a receipt's run connects to
are `Driver.run_refines` (LCB) and `Driver.run_refines_llvm` (LLVM), both stated for the
production bundle (`Driver.production`) only; a registry other than the one `Driver.production`
builds gets no source-level reading from them. The LLVM one also takes `P_registered_print`: the
catalog's printer proposition `P_print` on every well-formed BIR the registered LLVM edge emits
(`Concrete.Premises.P_registered_print`). It is a premise of that theorem and no replay term
discharges it.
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
the ones the verifier handed the term (a catalog premise of the replay environment). -/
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

/-- **What the record format attests.** The library's record format (`Evidence.Records.format`)
records one kind of per-build evidence: the Slice 1 SSA-pass node (`Obligation.ssaPasses`), whose
payload the terms check against the selected run (`Admits`). Apart from it, a receipt's image is
driver-attested and its certificate records no evidence node of its own. A checked term accepts
nothing else, on every slice, since it has no checker for anything else: an image-validation
binding (`ImageBinding.imageValidated`, with the image claim's smaller set of open premises) or a
certificate node carrying kernel-checked evidence would be accepted unexamined. `GraphChecks`
stays general; other per-edge evidence (R-0582) comes with a new format and the checks that read
it. -/
def Attested (r : Receipt) : Prop :=
  r.binding = .driverAttested ∧ ∀ node ∈ r.certificate.evidenceGraph, node.obligation = .ssaPasses

instance (r : Receipt) : Decidable (Attested r) := inferInstanceAs (Decidable (_ ∧ _))

/-- **Admission in both graphs, decided** (`Certificate.ReceiptSSAPassAdmission` at the run whose
SSA-pass fields are `fields`): the SSA-pass nodes of the certificate's graph and of the receipt's
graph are admitted against `fields` by the same rule (`Certificate.SSAPassAdmitted`). The terms
compute `fields` from the selected run (`Certificate.ssaFieldsOf`). -/
def Admits (fields : SSAFields) (r : Receipt) : Prop :=
  SSAPassAdmitted fields r.certificate.evidenceGraph ∧ SSAPassAdmitted fields r.evidenceGraph

instance (fields : SSAFields) (r : Receipt) : Decidable (Admits fields r) :=
  inferInstanceAs (Decidable (_ ∧ _))

/-- Admission decided at the run whose carriers are `c` is admission at the selected run. -/
theorem Admits.admission {key : Driver.InstanceKey} {inst : Driver.ExecutableInstance key}
    {p : Driver.ProfileFor key.backend} {input : Stages.Input} {c : Driver.Carriers key.slice p.val}
    (ran : Driver.carriersFor inst p (input.stageSourceFor key.slice) = .ok c) {r : Receipt}
    (admits : Admits (ssaFieldsOf (inst.passes p) c) r) : ReceiptSSAPassAdmission inst p input r :=
  ⟨(SSAPassAdmission.iff ran).mpr admits.1, (SSAPassAdmission.iff ran).mpr admits.2⟩

/-- The recorded note digest, if any, is the digest of the certificate's expected note for
`backend`, recomputed by the kernel (`Certificate.NoteDigest`). -/
def NoteDigestChecks (r : Receipt) (backend : Interfaces.BackendKind) : Prop :=
  r.note.all (fun d =>
    Digest.shaList .executableNote (Canonical.encode (ExpectedNote r.certificate r.certificateDigest backend)) ==
      some d) = true

instance (r : Receipt) (backend : Interfaces.BackendKind) : Decidable (NoteDigestChecks r backend) :=
  inferInstanceAs (Decidable (_ = true))

theorem NoteDigestChecks.digest {r : Receipt} {backend : Interfaces.BackendKind}
    (checks : NoteDigestChecks r backend) : NoteDigest r.certificate r.certificateDigest backend r.note := by
  unfold NoteDigestChecks at checks
  unfold NoteDigest
  cases note : r.note with
  | none => trivial
  | some d =>
    rw [note] at checks
    exact Digest.shaList_eq .executableNote _ ▸ beq_iff_eq.mp (by simpa using checks)

/-- The checks the LCB and LLVM terms make of a receipt's own fields, besides its certificate and
certificate digest: the executable digest, the replay commands and execution-trust list against the
verifier's, the attestation, the receipt graph and the note digest. A receipt with a produced
receipt's certificate and certificate digest is decided by exactly these (`Checks.iff_fields`,
`LLVMChecks.iff_fields`). -/
def ReceiptFieldChecks (env : Environment) (executable : Digest .executable) (r : Receipt)
    (backend : Interfaces.BackendKind) : Prop :=
  r.executable = executable ∧ r.replay = env.commands ∧ r.executionTrust = env.executionTrust ∧
  Attested r ∧ ReceiptGraphChecks r ∧ NoteDigestChecks r backend

instance (env : Environment) (executable : Digest .executable) (r : Receipt)
    (backend : Interfaces.BackendKind) : Decidable (ReceiptFieldChecks env executable r backend) :=
  inferInstanceAs (Decidable (_ ∧ _))

/-! ## LCB receipts -/

/-- The digests of the files only the native tools produce on the LCB path, computed outside the
term by the verifier's compiled `Digest.sha` over the published files (`lcb_body.o`, `lcb_rt.o`,
the pinned link inputs in link order, the executable). -/
structure NativeDigests where
  bodyObject : Digest .objectFile
  runtimeObject : Digest .objectFile
  linkInputs : List (Digest .linkInput)
  executable : Digest .executable

/-- The build's inputs apart from the published body: the slice and route of the claim it verifies,
the target it verifies the build for, the loaded source, the root manifest's bytes (`none` in
single-file mode), the published `lcb_rt.s`, the replay environment and the native file digests.
A build's publication takes these and assembles the body from the run (`Produce.lcbPublish`). -/
structure RunInputs where
  slice : ConcreteSpec.StageInterface.Slice
  route : Interfaces.Route
  target : Backend.LCB.Target
  input : Stages.Input
  manifest : Option ByteArray
  runtimeAssemblyFile : ByteArray
  env : Environment
  native : NativeDigests

/-- What the verifier hands the LCB term besides the receipt: the run's inputs (`RunInputs`) and the
published `lcb_body.s`. A build hands the producer the same values (`Produce.lcbReceipt`). -/
structure BuildInputs extends RunInputs where
  bodyAssemblyFile : ByteArray

/-- What the verifier hands the LCB term: the build's inputs and the receipt file's bytes. -/
structure Inputs extends BuildInputs where
  receipt : List UInt8

/-- The instance key the LCB term selects: the verifier's slice and route on the LCB backend. A
build's inputs (`BuildInputs`) select at the key of their run's (`i.key` is `i.toRunInputs.key`). -/
def RunInputs.key (i : RunInputs) : Driver.InstanceKey := ⟨i.slice, .lcb, i.route⟩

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
    r.certificate.profile.maxSSAWork r.certificate.profile.maxImageStackBytes ∧
  ProductionProfile lcbRoles r.certificate.profile r.certificate.tools ∧
  r.certificate.profile.target = i.target ∧
  r.certificate.loweringPath = lcbPath r.certificate.profile.target ∧
  Digest.shaList .bir (Canonical.encode bir) = some r.certificate.bir ∧
  LCBInputsAt i r.certificate.claim output r.certificate.inputs ∧
  r.certificate.orderedLinkInputs = i.native.linkInputs ∧
  NoteDigestChecks r .lcb

instance Checks.decidable (i : BuildInputs) (r : Receipt) {slice : ConcreteSpec.StageInterface.Slice}
    {profile : Interfaces.Profile} (bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice) profile)
    (output : Interfaces.LCBInput profile) : Decidable (Checks i r bir output) :=
  inferInstanceAs (Decidable (_ ∧ _))

/-- **The LCB checks of a receipt file read by `read`** (`check` reads within the record limits).
Decode the receipt file, refuse a recorded target other than the verifier's
before anything runs (the kernel does not evaluate the compatibility emitter, so assembling the
output of another target's run would not reduce; round 7), select the verifier's slice and route
at the LCB profile the recorded profile selects, with the recorded claim, rerun the
instance on the source with the parse taken from the certified sparse engine
(`Driver.KernelEval.carriersSparse`: the registered parser is impractical to evaluate in the
kernel, and the two agree, `KernelEval.carriers_of_sparse`), assemble the body on the verified
path of the verifier's target (`kernelBody`), check (`Checks`, which binds the recorded target to
the verifier's), and admit the SSA-pass nodes of both graphs against the run (`Admits`). -/
def checkWith (read : List UInt8 → Option Receipt) (registry : ClaimRegistry) (i : Inputs) : Bool :=
  match read i.receipt with
  | none => false
  | some r =>
    if r.certificate.profile.target = i.target then
      match Driver.selectClaim registry i.key
          ⟨Premises.RegistryLCBProfile r.certificate.profile, rfl⟩ r.certificate.claim with
      | .error _ => false
      | .ok sel =>
        match Driver.KernelEval.carriersSparse (sel.inst.passes sel.profile) i.route
            (i.input.stageSourceFor i.slice) with
        | some (.ok c) =>
          kernelBody (lcbPath i.target) c.output i.bodyAssemblyFile &&
            @decide _ (Checks.decidable i.toBuildInputs r c.bir c.output) &&
            decide (Admits (ssaFieldsOf (sel.inst.passes sel.profile) c) r)
        | _ => false
    else false

/-- **The LCB term**: `checkWith` the receipt read within the record limits. -/
def check (registry : ClaimRegistry) (i : Inputs) : Bool :=
  checkWith (Records.receiptFile.readBounded Records.within) registry i

/-- **The limits guard the term**: it is exactly the record limits and the same checks of the
receipt read without them. -/
theorem check_eq_within (registry : ClaimRegistry) (i : Inputs) :
    check registry i = (Records.within i.receipt && checkWith Records.receiptFile.read registry i) := by
  unfold check checkWith Wire.Codec.readBounded
  cases Records.within i.receipt <;> rfl

/-- A passing check decodes a receipt, selects its claim at the verifier's key and runs the
instance, and the checks hold of exactly that run. -/
theorem check_sound {registry : ClaimRegistry} {i : Inputs} (passed : check registry i = true) :
    ∃ r, Records.receiptFile.readBounded Records.within i.receipt = some r ∧
    ∃ sel, Driver.selectClaim registry i.key
        ⟨Premises.RegistryLCBProfile r.certificate.profile, rfl⟩ r.certificate.claim = .ok sel ∧
    ∃ bir output, InstanceRunAt sel.inst sel.profile i.input bir output ∧
      KernelBody (lcbPath i.target) output i.bodyAssemblyFile ∧
      Checks i.toBuildInputs r bir output ∧ ReceiptSSAPassAdmission sel.inst sel.profile i.input r := by
  unfold check checkWith at passed
  split at passed
  · cases passed
  · rename_i r decoded
    split at passed
    · split at passed
      · cases passed
      · rename_i sel selected
        split at passed
        · rename_i c ran
          obtain ⟨⟨body, checks⟩, admits⟩ := by simpa only [Bool.and_eq_true] using passed
          exact ⟨r, decoded, sel, selected, c.bir, c.output,
            ⟨c, Driver.KernelEval.carriers_of_sparse ran, rfl, rfl⟩, kernelBody_sound body,
            @of_decide_eq_true _ (Checks.decidable i.toBuildInputs r c.bir c.output) checks,
            Admits.admission (Driver.KernelEval.carriers_of_sparse ran) (of_decide_eq_true admits)⟩
        · cases passed
    · cases passed

/-- **`r'` regraphs `r`**: `r'`'s certificate is `r`'s with its own evidence graph, and `r'`'s
certificate digest is the digest of its certificate's canonical encoding (as the producer computes
it, `Produce.receipt`). A receipt with `r`'s certificate and certificate digest regraphs `r` when
`r`'s digest is its certificate's (`Regraphs.of_same`). -/
def Regraphs (r r' : Receipt) : Prop :=
  r'.certificate = { r.certificate with evidenceGraph := r'.certificate.evidenceGraph } ∧
    Digest.shaList .preLinkCertificate (Canonical.encode r'.certificate) = some r'.certificateDigest

/-- A receipt with the certificate and certificate digest of a receipt whose certificate digest is
its certificate's regraphs it. -/
theorem Regraphs.of_same {r r' : Receipt}
    (hashed : Digest.shaList .preLinkCertificate (Canonical.encode r.certificate) = some r.certificateDigest)
    (cert : r'.certificate = r.certificate) (digest : r'.certificateDigest = r.certificateDigest) :
    Regraphs r r' :=
  ⟨by rw [cert], by rw [cert, digest]; exact hashed⟩

/-- **The receipt's own fields.** Where the checks hold of a receipt `r`, they hold of a receipt
that regraphs `r` (`Regraphs`: `r`'s certificate with another evidence graph, and the digest of that
certificate) exactly when its own fields pass (`ReceiptFieldChecks`): every other check reads only
the certificate's other fields and the digest of the certificate. -/
theorem Checks.iff_fields {i : BuildInputs} {r r' : Receipt} {slice : ConcreteSpec.StageInterface.Slice}
    {profile : Interfaces.Profile} {bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice) profile}
    {output : Interfaces.LCBInput profile} (checks : Checks i r bir output) (regraphs : Regraphs r r') :
    Checks i r' bir output ↔ ReceiptFieldChecks i.env i.native.executable r' .lcb := by
  obtain ⟨⟨format, -, -, -, -⟩, -, -, identity, project, production, target, path, hbir, inputs, links, -⟩ :=
    checks
  obtain ⟨cert, sha⟩ := regraphs
  obtain ⟨_, _, ⟨_, _, _, _, _, _, _, _, _, _⟩, _, _, _, _, _, _, _⟩ := r
  obtain ⟨_, _, ⟨_, _, _, _, _, _, _, _, _, _⟩, _, _, _, _, _, _, _⟩ := r'
  simp only [PreLinkCertificate.mk.injEq] at cert
  obtain ⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl, -, rfl, rfl⟩ := cert
  constructor
  · rintro ⟨⟨-, exe, -, commands, trust⟩, attested, graph, -, -, -, -, -, -, -, -, note⟩
    exact ⟨exe, commands, trust, attested, graph, note⟩
  · rintro ⟨exe, commands, trust, attested, graph, note⟩
    exact ⟨⟨format, exe, sha, commands, trust⟩, attested, graph, identity, project, production, target, path,
      hbir, inputs, links, note⟩

/-- **Refusal by a check.** The file of a receipt the checks refuse at every run's carriers is
refused, for every registry. -/
theorem check_refused {registry : ClaimRegistry} {i : BuildInputs} {r : Receipt}
    (refuses : ∀ {profile : Interfaces.Profile}
      (bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage i.slice) profile)
      (output : Interfaces.LCBInput profile), ¬ Checks i r bir output) :
    check registry ⟨i, Records.receiptFile.encode r⟩ = false := by
  cases passed : check registry ⟨i, Records.receiptFile.encode r⟩ with
  | false => rfl
  | true =>
    obtain ⟨r', decoded, _, _, bir, output, _, _, checks, _⟩ := check_sound passed
    have same : r' = r :=
      Records.receiptFile.encode_injective ((Wire.Codec.readBounded_eq_some_iff _).1 decoded).1.symm
    subst same
    exact absurd checks (refuses bir output)

/-- **Refusal by admission.** The file of a receipt whose SSA-pass nodes are not admitted at the
selected run is refused, for every registry: at every selection at the verifier's key and every run
of the selected instance, `Admits` fails of the run's fields. -/
theorem check_unadmitted {registry : ClaimRegistry} {i : BuildInputs} {r : Receipt}
    (refuses : ∀ (sel : ClaimSelection i.key ⟨Premises.RegistryLCBProfile r.certificate.profile, rfl⟩)
      (c : Driver.Carriers i.slice (Premises.RegistryLCBProfile r.certificate.profile)),
      Driver.carriersFor sel.inst sel.profile (i.input.stageSourceFor i.slice) = .ok c →
      ¬ Admits (ssaFieldsOf (sel.inst.passes sel.profile) c) r) :
    check registry ⟨i, Records.receiptFile.encode r⟩ = false := by
  cases passed : check registry ⟨i, Records.receiptFile.encode r⟩ with
  | false => rfl
  | true =>
    obtain ⟨r', decoded, sel, _, _, _, ⟨c, ran, -, -⟩, _, _, admitted⟩ := check_sound passed
    have same : r' = r :=
      Records.receiptFile.encode_injective ((Wire.Codec.readBounded_eq_some_iff _).1 decoded).1.symm
    subst same
    exact (refuses sel c ran ⟨admitted.1 c ran, admitted.2 c ran⟩).elim

/-- **Refusal by selection.** The file of a receipt whose recorded claim the registry does not
select at the verifier's key and the LCB profile its recorded profile selects is refused. -/
theorem check_unselected {registry : ClaimRegistry} {i : BuildInputs} {r : Receipt}
    {profile : ImageTheorem.Profile} (recordedProfile : r.certificate.profile = profile)
    {claim : Driver.ClaimId} (recordedClaim : r.certificate.claim = claim)
    (unselected : (Driver.selectClaim registry i.key ⟨Premises.RegistryLCBProfile profile, rfl⟩ claim matches .error _) =
      true) :
    check registry ⟨i, Records.receiptFile.encode r⟩ = false := by
  subst recordedProfile recordedClaim
  cases passed : check registry ⟨i, Records.receiptFile.encode r⟩ with
  | false => rfl
  | true =>
    obtain ⟨r', decoded, sel, selected, -⟩ := check_sound passed
    have same : r' = r :=
      Records.receiptFile.encode_injective ((Wire.Codec.readBounded_eq_some_iff _).1 decoded).1.symm
    subst same
    rw [selected] at unselected
    cases unselected

/-- **Refusal by decoding.** A file the receipt codec does not read is refused, for every registry
and input. -/
theorem check_unread {registry : ClaimRegistry} {i : BuildInputs} {file : List UInt8}
    (unread : Records.receiptFile.read file = none) : check registry ⟨i, file⟩ = false := by
  cases passed : check registry ⟨i, file⟩ with
  | false => rfl
  | true =>
    obtain ⟨r, decoded, -⟩ := check_sound passed
    have encoded : file = Records.receiptFile.encode r := ((Wire.Codec.readBounded_eq_some_iff _).1 decoded).1
    rw [encoded, Wire.Codec.read_encode] at unread
    cases unread

/-- The verifier read the published LCB build: the `lcb_body.s` and `lcb_rt.s` bytes it handed
the term are the build's body and runtime assembly (`P_lean_runtime`, file reading), and the
native object digests are `Digest.sha` of the build's objects and of the published executable
`exe` (`P_lean_runtime` with `P_lean_compiler`, compiled hashing). The link inputs' digests are the
certificate's by the tool handoff (`PreLinkToolsMatch`), so they are not read here. -/
def ReadsBuild (i : BuildInputs) (build : Premises.RegistryLCBBuild) (exe : ByteArray) : Prop :=
  build.bodyAssembly = i.bodyAssemblyFile ∧ build.runtimeAssembly = i.runtimeAssemblyFile ∧
  Digest.sha .objectFile build.bodyObject = some i.native.bodyObject ∧
  Digest.sha .objectFile build.runtimeObject = some i.native.runtimeObject ∧
  Digest.sha .executable exe = some i.native.executable

/-- **The recorded LCB inputs match the native build the verifier read**: inputs the term accepts
(`LCBInputsAt`) are those of a build the verifier read whose revision and compiler identity are the
pinned backend's. -/
theorem LCBInputsAt.registry {i : BuildInputs} {claim : Driver.ClaimId} {profile : Interfaces.Profile}
    {output : Interfaces.LCBInput profile} {inputs : BackendInputs} (at_ : LCBInputsAt i claim output inputs)
    {build : Premises.RegistryLCBBuild} {exe : ByteArray} (reads : ReadsBuild i build exe)
    (revision : pinnedLCBRevision = some build.revision)
    (compilerIdentity : build.compilerIdentity = LeanCompilerBackend.Verified.compilerBuildIdentity) :
    RegistryInputsMatch inputs output build := by
  obtain ⟨bodyFile, runtimeFile, bodyObject, runtimeObject, _⟩ := reads
  unfold RegistryInputsMatch
  revert at_
  cases inputs with
  | llvm _ => intro at_; exact at_.elim
  | lcb l =>
    rintro ⟨rev, compiler, function, job, sites, runtimeInput, _, _, bodyDigest, runtimeDigest,
      bodyObj, runtimeObj⟩
    exact ⟨Option.some.inj (rev.symm.trans revision), compiler.trans compilerIdentity.symm,
      Digest.shaList_eq .lcbFunction _ ▸ function, Digest.shaList_eq .lcbJob _ ▸ job,
      Digest.shaList_eq .siteTable _ ▸ sites, Digest.shaList_bytes .runtimeInput _ ▸ runtimeInput,
      bodyFile ▸ Digest.shaList_bytes .assembly _ ▸ bodyDigest,
      runtimeFile ▸ Digest.shaList_bytes .assembly _ ▸ runtimeDigest,
      bodyObj ▸ bodyObject, runtimeObj ▸ runtimeObject⟩

/-- **The certificate envelope from the checks' parts**: a certificate in the library's format whose
identity, lowering path, BIR digest and LCB inputs the term accepts passes `PreLinkEnvelope` at
every replay context the environment identifies and every native build the verifier read whose
revision and compiler identity are the pinned backend's. -/
theorem preLinkEnvelope_of {i : BuildInputs} {c : PreLinkCertificate} {slice : ConcreteSpec.StageInterface.Slice}
    {profile : Interfaces.Profile} {bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice) profile}
    {output : Interfaces.LCBInput profile} (format : c.claim.format = Evidence.Records.format)
    (identity : IdentityChecks i.env i.input c.identity)
    (lowering : c.loweringPath = lcbPath c.profile.target)
    (birDigest : Digest.shaList .bir (Canonical.encode bir) = some c.bir)
    (inputs : LCBInputsAt i c.claim output c.inputs)
    {ctx : ReplayContext} (env_id : IdentityOf ctx i.env)
    {build : Premises.RegistryLCBBuild} {exe : ByteArray} (reads : ReadsBuild i build exe)
    (revision : pinnedLCBRevision = some build.revision)
    (compilerIdentity : build.compilerIdentity = LeanCompilerBackend.Verified.compilerBuildIdentity) :
    PreLinkEnvelope ctx i.input c bir output build :=
  ⟨format, identity.matches env_id, lowering, Digest.shaList_eq .bir _ ▸ birDigest,
    inputs.registry reads revision compilerIdentity⟩

/-- **`RegistryReceiptChecks` from the checks' parts**: every conjunct of `Checks` but `Attested`
and the recorded target (which `RegistryReceiptChecks` does not state), with the selected run and
claim, at every replay context the environment identifies, every native build the verifier read,
and the tool handoff (`PreLinkToolsMatch`, which also gives the build's pinned revision and compiler
identity) and the note's placement (`NotePlaced`) of that build. -/
theorem registryReceiptChecks_of {i : BuildInputs} {r : Receipt}
    {sel : ClaimSelection ⟨i.slice, .lcb, i.route⟩ ⟨Premises.RegistryLCBProfile r.certificate.profile, rfl⟩}
    {bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage i.slice)
      (Premises.RegistryLCBProfile r.certificate.profile)}
    {output : Interfaces.LCBInput (Premises.RegistryLCBProfile r.certificate.profile)}
    (envelope : EnvelopeChecks i.env i.native.executable r) (graph : ReceiptGraphChecks r)
    (identity : IdentityChecks i.env i.input r.certificate.identity)
    (project : ProjectMatches i.manifest r.certificate.identity.manifest r.certificate.identity.languageRules
      r.certificate.profile.maxSSAWork r.certificate.profile.maxImageStackBytes)
    (lowering : r.certificate.loweringPath = lcbPath r.certificate.profile.target)
    (birDigest : Digest.shaList .bir (Canonical.encode bir) = some r.certificate.bir)
    (inputs : LCBInputsAt i r.certificate.claim output r.certificate.inputs)
    (note : NoteDigestChecks r .lcb)
    (admitted : ReceiptSSAPassAdmission sel.inst sel.profile i.input r)
    (ran : InstanceRunAt sel.inst sel.profile i.input bir output) (claim : r.certificate.claim = sel.claim)
    {ctx : ReplayContext} (env_id : IdentityOf ctx i.env)
    {build : Premises.RegistryLCBBuild} {exe : ByteArray} (reads : ReadsBuild i build exe)
    {tools : NativeTools} {format : NoteFormat}
    (handoff : PreLinkToolsMatch ctx tools r.certificate output build)
    (placed : NotePlaced format r.certificate r.certificateDigest .lcb build.image exe r.note) :
    RegistryReceiptChecks ctx tools format i.input i.manifest r sel bir output build exe :=
  ⟨envelope.envelope env_id reads.2.2.2.2,
    preLinkEnvelope_of envelope.1 identity lowering birDigest inputs env_id reads handoff.2.2.1
      handoff.2.2.2.1,
    handoff, ⟨note.digest, placed⟩, graph, admitted, ran, project, claim⟩

/-- **The checks give every conjunct of `RegistryReceiptChecks` but the native tools' and the
note's placement** at every replay context the environment identifies and every native build the
verifier read: with the tool handoff (`PreLinkToolsMatch`, which also gives the build's pinned
revision and compiler identity) and the note's placement (`NotePlaced`) of the native build, the
receipt passes `RegistryReceiptChecks` (`registryReceiptChecks_of`). -/
theorem Checks.registry {i : BuildInputs} {r : Receipt}
    {sel : ClaimSelection ⟨i.slice, .lcb, i.route⟩ ⟨Premises.RegistryLCBProfile r.certificate.profile, rfl⟩}
    {bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage i.slice)
      (Premises.RegistryLCBProfile r.certificate.profile)}
    {output : Interfaces.LCBInput (Premises.RegistryLCBProfile r.certificate.profile)}
    (checks : Checks i r bir output) (admitted : ReceiptSSAPassAdmission sel.inst sel.profile i.input r)
    (ran : InstanceRunAt sel.inst sel.profile i.input bir output)
    (claim : r.certificate.claim = sel.claim)
    {ctx : ReplayContext} (env_id : IdentityOf ctx i.env)
    {build : Premises.RegistryLCBBuild} {exe : ByteArray} (reads : ReadsBuild i build exe)
    {tools : NativeTools} {format : NoteFormat}
    (handoff : PreLinkToolsMatch ctx tools r.certificate output build)
    (placed : NotePlaced format r.certificate r.certificateDigest .lcb build.image exe r.note) :
    RegistryReceiptChecks ctx tools format i.input i.manifest r sel bir output build exe :=
  let ⟨envelope, _, graph, identity, project, _, _, lowering, birDigest, inputs, _, note⟩ := checks
  registryReceiptChecks_of envelope graph identity project lowering birDigest inputs note admitted ran
    claim env_id reads handoff placed

/-- **LCB replay soundness.** A passing check decodes the receipt file within the record limits to a
receipt whose recorded claim selects an instance at the verifier's slice and route
(`Driver.selectClaim`), whose recorded profile is the production profile of its target, SSA work limit
and image stack budget with its tool pins (`ProductionProfile`, so the first conjunct of the tool
handoff's `ToolPinsMatch` holds, `ToolPinsMatch.iff_pinned`) and whose recorded target is the
verifier's; that instance's run at the recorded profile gives a BIR carrier and output, on the verified
LCB path of the verifier's target the published body is the kernel's assembly of that output
(`KernelBody`), and at every replay context the environment identifies, every native build the verifier
read, and every native tools and note format under which the certificate passes the tool handoff and the
note is placed, the receipt passes `RegistryReceiptChecks` at that selection, run and build. -/
theorem sound {registry : ClaimRegistry} {i : Inputs} (passed : check registry i = true) :
    ∃ r, Records.receiptFile.readBounded Records.within i.receipt = some r ∧
    ∃ sel, Driver.selectClaim registry i.key
        ⟨Premises.RegistryLCBProfile r.certificate.profile, rfl⟩ r.certificate.claim = .ok sel ∧
    Attested r ∧ ProductionProfile lcbRoles r.certificate.profile r.certificate.tools ∧
    r.certificate.profile.target = i.target ∧
    ∃ bir output, KernelBody (lcbPath i.target) output i.bodyAssemblyFile ∧
      ∀ (ctx : ReplayContext), IdentityOf ctx i.env →
      ∀ (build : Premises.RegistryLCBBuild) (exe : ByteArray), ReadsBuild i.toBuildInputs build exe →
      ∀ (tools : NativeTools) (format : NoteFormat),
        PreLinkToolsMatch ctx tools r.certificate output build →
        NotePlaced format r.certificate r.certificateDigest .lcb build.image exe r.note →
        RegistryReceiptChecks ctx tools format i.input i.manifest r sel bir output build exe := by
  obtain ⟨r, decoded, sel, selected, bir, output, ran, body, checks, admitted⟩ := check_sound passed
  have ⟨_, attested, _, _, _, production, target, _⟩ := checks
  exact ⟨r, decoded, sel, selected, attested, production, target, bir, output, body,
    fun _ env_id _ _ reads _ _ handoff placed =>
      checks.registry admitted ran (Driver.selectClaim_ok selected).2.2.1.symm env_id reads handoff placed⟩

/-- **What a replayed SSA-pass correspondence fact establishes** (obligation 3 of "Obligations for
7d.4", `docs/compiler/STAGE_INTERFACES.md`, at the LCB term). A passing check under the Slice 1
registration (`Certificate.slice1Claims`, any evidence reader) is at a Slice 1 verifier (the
registration selects only Slice 1 keys, `Driver.slice1Claims_slice`) and decodes the receipt file to
a receipt every `ssaPassCorrespondence` fact of which is the projection of a node of its graphs
carrying a payload `q` (`Certificate.SSAPassFact`), at the Slice 1 bundle's run of the input at the
recorded profile, whose SSA endpoints `q` names and `Driver.Slice1.SSAPassExact` relates
(`Certificate.SSAPassEndpoints`; `Certificate.ssaPassCorrespondence_of_fact`). -/
theorem check_ssaPassCorrespondence {reader : ClaimEvidence ConcreteSpec.StageInterface.sliceOne} {i : Inputs}
    (passed : check (slice1Claims reader) i = true) :
    i.slice = ConcreteSpec.StageInterface.sliceOne ∧
    ∃ r, Records.receiptFile.readBounded Records.within i.receipt = some r ∧
      ∀ fact ∈ r.facts, fact.judgment = .ssaPassCorrespondence →
      ∃ c, Driver.carriers (Driver.Slice1.passes (Premises.RegistryLCBProfile r.certificate.profile)) i.route
          (i.input.stageSourceFor ConcreteSpec.StageInterface.sliceOne) = .ok c ∧
        ∃ q, SSAPassFact (r.certificate.evidenceGraph ++ r.evidenceGraph) fact q ∧
          SSAPassEndpoints (Driver.Slice1.passes (Premises.RegistryLCBProfile r.certificate.profile)) c q := by
  have slice : i.slice = ConcreteSpec.StageInterface.sliceOne := by
    obtain ⟨_, _, _, selected, -⟩ := check_sound passed
    exact Driver.slice1Claims_slice selected
  refine ⟨slice, ?_⟩
  cases i with | mk build file =>
  cases build with | mk run body =>
  cases run with | mk sl route target input manifest runtime env native =>
  dsimp only at slice
  subst slice
  obtain ⟨r, decoded, sel, selected, bir, output, ran, -, checks, admitted⟩ := check_sound passed
  refine ⟨r, decoded, fun fact member judgment => ?_⟩
  obtain ⟨c, carried, -, -, rest⟩ :=
    ssaPassCorrespondence_of_fact selected ran checks.2.2.1 admitted member judgment
  exact ⟨c, carried, rest⟩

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
verifies, the target it verifies the build for, the loaded source, the root manifest's bytes, the
replay environment and the native file digests. The two modules are not inputs: the kernel renders
them from the run. -/
structure LLVMBuildInputs where
  slice : ConcreteSpec.StageInterface.Slice
  route : Interfaces.Route
  target : Backend.LCB.Target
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
    r.certificate.profile.maxSSAWork r.certificate.profile.maxImageStackBytes ∧
  ProductionProfile llvmRoles r.certificate.profile r.certificate.tools ∧
  r.certificate.profile.target = i.target ∧
  r.certificate.loweringPath = .llvm ∧
  Digest.shaList .bir (Canonical.encode bir) = some r.certificate.bir ∧
  LLVMInputsAt i r.certificate.claim output r.certificate.inputs ∧
  r.certificate.orderedLinkInputs = i.native.linkInputs ∧
  NoteDigestChecks r .llvm

instance LLVMChecks.decidable (i : LLVMBuildInputs) (r : Receipt) {slice : ConcreteSpec.StageInterface.Slice}
    {profile : Interfaces.Profile} (bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice) profile)
    (output : Interfaces.LLVMInput profile) : Decidable (LLVMChecks i r bir output) :=
  inferInstanceAs (Decidable (_ ∧ _))

/-- **The LLVM checks of a receipt file read by `read`** (`checkLLVM` reads within the record
limits). Decode the receipt file, refuse a recorded target other than the verifier's or a lowering
path other than LLVM before anything runs (both are conjuncts of `LLVMChecks`, compared first because
they are cheap), select the verifier's slice and route at the LLVM profile the recorded profile
selects, rerun the instance on the source through the sparse parse, check (`LLVMChecks`), and admit
the SSA-pass nodes of both graphs against the run (`Admits`). -/
def checkLLVMWith (read : List UInt8 → Option Receipt) (registry : ClaimRegistry) (i : LLVMInputs) : Bool :=
  match read i.receipt with
  | none => false
  | some r =>
    if r.certificate.profile.target = i.target ∧ r.certificate.loweringPath = .llvm then
      match Driver.selectClaim registry i.key
          ⟨Premises.RegistryLLVMProfile r.certificate.profile, rfl⟩ r.certificate.claim with
      | .error _ => false
      | .ok sel =>
        match Driver.KernelEval.carriersSparse (sel.inst.passes sel.profile) i.route
            (i.input.stageSourceFor i.slice) with
        | some (.ok c) =>
          @decide _ (LLVMChecks.decidable i.toLLVMBuildInputs r c.bir c.output) &&
            decide (Admits (ssaFieldsOf (sel.inst.passes sel.profile) c) r)
        | _ => false
    else false

/-- **The LLVM term**: `checkLLVMWith` the receipt read within the record limits. -/
def checkLLVM (registry : ClaimRegistry) (i : LLVMInputs) : Bool :=
  checkLLVMWith (Records.receiptFile.readBounded Records.within) registry i

/-- The limits guard the LLVM term. -/
theorem checkLLVM_eq_within (registry : ClaimRegistry) (i : LLVMInputs) :
    checkLLVM registry i =
      (Records.within i.receipt && checkLLVMWith Records.receiptFile.read registry i) := by
  unfold checkLLVM checkLLVMWith Wire.Codec.readBounded
  cases Records.within i.receipt <;> rfl

theorem checkLLVM_sound {registry : ClaimRegistry} {i : LLVMInputs} (passed : checkLLVM registry i = true) :
    ∃ r, Records.receiptFile.readBounded Records.within i.receipt = some r ∧
    ∃ sel, Driver.selectClaim registry i.key
        ⟨Premises.RegistryLLVMProfile r.certificate.profile, rfl⟩ r.certificate.claim = .ok sel ∧
    ∃ bir output, InstanceRunAt sel.inst sel.profile i.input bir output ∧
      LLVMChecks i.toLLVMBuildInputs r bir output ∧ ReceiptSSAPassAdmission sel.inst sel.profile i.input r := by
  unfold checkLLVM checkLLVMWith at passed
  split at passed
  · cases passed
  · rename_i r decoded
    split at passed
    case isFalse => cases passed
    split at passed
    · cases passed
    · rename_i sel selected
      split at passed
      · rename_i c ran
        obtain ⟨checks, admits⟩ := Bool.and_eq_true_iff.mp passed
        exact ⟨r, decoded, sel, selected, c.bir, c.output,
          ⟨c, Driver.KernelEval.carriers_of_sparse ran, rfl, rfl⟩,
          @of_decide_eq_true _ (LLVMChecks.decidable i.toLLVMBuildInputs r c.bir c.output) checks,
          Admits.admission (Driver.KernelEval.carriers_of_sparse ran) (of_decide_eq_true admits)⟩
      · cases passed

/-- **What a replayed SSA-pass correspondence fact establishes, at the LLVM term**
(`check_ssaPassCorrespondence` for `checkLLVM`): a passing check under the Slice 1 registration is
at a Slice 1 verifier and decodes the receipt file to a receipt every `ssaPassCorrespondence` fact
of which is the projection of a node carrying a payload `q` (`Certificate.SSAPassFact`), at the
Slice 1 bundle's run of the input at the LLVM profile the recorded profile selects, whose SSA
endpoints `q` names and `Driver.Slice1.SSAPassExact` relates (`Certificate.SSAPassEndpoints`). -/
theorem checkLLVM_ssaPassCorrespondence {reader : ClaimEvidence ConcreteSpec.StageInterface.sliceOne}
    {i : LLVMInputs} (passed : checkLLVM (slice1Claims reader) i = true) :
    i.slice = ConcreteSpec.StageInterface.sliceOne ∧
    ∃ r, Records.receiptFile.readBounded Records.within i.receipt = some r ∧
      ∀ fact ∈ r.facts, fact.judgment = .ssaPassCorrespondence →
      ∃ c, Driver.carriers (Driver.Slice1.passes (Premises.RegistryLLVMProfile r.certificate.profile)) i.route
          (i.input.stageSourceFor ConcreteSpec.StageInterface.sliceOne) = .ok c ∧
        ∃ q, SSAPassFact (r.certificate.evidenceGraph ++ r.evidenceGraph) fact q ∧
          SSAPassEndpoints (Driver.Slice1.passes (Premises.RegistryLLVMProfile r.certificate.profile)) c q := by
  have slice : i.slice = ConcreteSpec.StageInterface.sliceOne := by
    obtain ⟨_, _, _, selected, -⟩ := checkLLVM_sound passed
    exact Driver.slice1Claims_slice selected
  refine ⟨slice, ?_⟩
  cases i with | mk build file =>
  cases build with | mk sl route target input manifest env native =>
  dsimp only at slice
  subst slice
  obtain ⟨r, decoded, sel, selected, bir, output, ran, checks, admitted⟩ := checkLLVM_sound passed
  refine ⟨r, decoded, fun fact member judgment => ?_⟩
  obtain ⟨c, carried, -, -, rest⟩ :=
    ssaPassCorrespondence_of_fact selected ran checks.2.2.1 admitted member judgment
  exact ⟨c, carried, rest⟩

/-- **The receipt's own fields** (`Checks.iff_fields`, for the LLVM checks). -/
theorem LLVMChecks.iff_fields {i : LLVMBuildInputs} {r r' : Receipt}
    {slice : ConcreteSpec.StageInterface.Slice} {profile : Interfaces.Profile}
    {bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice) profile}
    {output : Interfaces.LLVMInput profile} (checks : LLVMChecks i r bir output)
    (cert : r'.certificate = r.certificate) (digest : r'.certificateDigest = r.certificateDigest) :
    LLVMChecks i r' bir output ↔ ReceiptFieldChecks i.env i.native.executable r' .llvm := by
  obtain ⟨⟨format, -, sha, -, -⟩, -, -, identity, project, production, target, path, hbir, inputs, links, -⟩ :=
    checks
  constructor
  · rintro ⟨⟨-, exe, -, commands, trust⟩, attested, graph, -, -, -, -, -, -, -, -, note⟩
    exact ⟨exe, commands, trust, attested, graph, note⟩
  · rintro ⟨exe, commands, trust, attested, graph, note⟩
    rw [← cert] at format sha identity project production target path hbir inputs links
    rw [← digest] at sha
    exact ⟨⟨format, exe, sha, commands, trust⟩, attested, graph, identity, project, production, target, path,
      hbir, inputs, links, note⟩

/-- **Refusal by a check** (`check_refused`, for the LLVM term). -/
theorem checkLLVM_refused {registry : ClaimRegistry} {i : LLVMBuildInputs} {r : Receipt}
    (refuses : ∀ {profile : Interfaces.Profile}
      (bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage i.slice) profile)
      (output : Interfaces.LLVMInput profile), ¬ LLVMChecks i r bir output) :
    checkLLVM registry ⟨i, Records.receiptFile.encode r⟩ = false := by
  cases passed : checkLLVM registry ⟨i, Records.receiptFile.encode r⟩ with
  | false => rfl
  | true =>
    obtain ⟨r', decoded, _, _, bir, output, _, checks, _⟩ := checkLLVM_sound passed
    have same : r' = r :=
      Records.receiptFile.encode_injective ((Wire.Codec.readBounded_eq_some_iff _).1 decoded).1.symm
    subst same
    exact absurd checks (refuses bir output)

/-- **Refusal by selection** (`check_unselected`, for the LLVM term). -/
theorem checkLLVM_unselected {registry : ClaimRegistry} {i : LLVMBuildInputs} {r : Receipt}
    {profile : ImageTheorem.Profile} (recordedProfile : r.certificate.profile = profile)
    {claim : Driver.ClaimId} (recordedClaim : r.certificate.claim = claim)
    (unselected : (Driver.selectClaim registry i.key ⟨Premises.RegistryLLVMProfile profile, rfl⟩ claim matches .error _) =
      true) :
    checkLLVM registry ⟨i, Records.receiptFile.encode r⟩ = false := by
  subst recordedProfile recordedClaim
  cases passed : checkLLVM registry ⟨i, Records.receiptFile.encode r⟩ with
  | false => rfl
  | true =>
    obtain ⟨r', decoded, sel, selected, -⟩ := checkLLVM_sound passed
    have same : r' = r :=
      Records.receiptFile.encode_injective ((Wire.Codec.readBounded_eq_some_iff _).1 decoded).1.symm
    subst same
    rw [selected] at unselected
    cases unselected

/-- The verifier read the published LLVM build: the native digests are `Digest.sha` of the build's
objects and link inputs and of the published executable `exe` (`P_lean_runtime` with
`P_lean_compiler`, compiled hashing). -/
def ReadsLLVMBuild (i : LLVMBuildInputs) (build : Premises.RegistryLLVMBuild) (exe : ByteArray) : Prop :=
  Digest.sha .objectFile build.componentObject = some i.native.componentObject ∧
  Digest.sha .objectFile build.launcherObject = some i.native.launcherObject ∧
  build.linkInputs.mapM (Digest.sha .linkInput) = some i.native.linkInputs ∧
  Digest.sha .executable exe = some i.native.executable

/-- **`RegistryLLVMPreLinkChecks` from the checks' parts**: a certificate in the library's format
whose identity, project, lowering path, BIR digest, LLVM inputs and link inputs the term accepts,
of the selected run and claim, passes at every replay context the environment identifies, every
native build the verifier read, and tool pins that pass `ToolPinsMatch`. -/
theorem registryLLVMPreLinkChecks_of {i : LLVMBuildInputs} {c : PreLinkCertificate}
    {sel : ClaimSelection ⟨i.slice, .llvm, i.route⟩ ⟨Premises.RegistryLLVMProfile c.profile, rfl⟩}
    {bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage i.slice) (Premises.RegistryLLVMProfile c.profile)}
    {output : Interfaces.LLVMInput (Premises.RegistryLLVMProfile c.profile)}
    (format : c.claim.format = Evidence.Records.format)
    (identity : IdentityChecks i.env i.input c.identity)
    (project : ProjectMatches i.manifest c.identity.manifest c.identity.languageRules c.profile.maxSSAWork
      c.profile.maxImageStackBytes)
    (lowering : c.loweringPath = .llvm)
    (birDigest : Digest.shaList .bir (Canonical.encode bir) = some c.bir)
    (inputs : LLVMInputsAt i c.claim output c.inputs)
    (links : c.orderedLinkInputs = i.native.linkInputs)
    (ran : InstanceRunAt sel.inst sel.profile i.input bir output) (claim : c.claim = sel.claim)
    {ctx : ReplayContext} (env_id : IdentityOf ctx i.env)
    {build : Premises.RegistryLLVMBuild} {exe : ByteArray} (reads : ReadsLLVMBuild i build exe)
    (pins : ToolPinsMatch ctx c) :
    RegistryLLVMPreLinkChecks ctx i.input i.manifest c sel bir output build := by
  obtain ⟨componentObject, launcherObject, linkInputs, _⟩ := reads
  refine ⟨format, identity.matches env_id, lowering, Digest.shaList_eq .bir _ ▸ birDigest, ?_, pins,
    links ▸ linkInputs, ran, project, claim⟩
  unfold RegistryLLVMInputsMatch
  revert inputs
  cases c.inputs with
  | lcb _ => intro inputs; exact inputs.elim
  | llvm l =>
    rintro ⟨component, launcher, _, componentObj, launcherObj⟩
    exact ⟨Digest.shaList_bytes .llvmModule _ ▸ component, Digest.shaList_bytes .llvmModule _ ▸ launcher,
      componentObj ▸ componentObject, launcherObj ▸ launcherObject⟩

/-- **LLVM replay soundness.** A passing check decodes the receipt file within the record limits
to a receipt whose recorded claim selects an instance at the verifier's slice and route, whose
recorded profile is the production profile with its tool pins (`ProductionProfile`, so
`ToolPinsMatch` is exactly the resolution of the pins, `ToolPinsMatch.iff_pinned`), whose
recorded target is the verifier's and whose recorded note digest, if any, is that of its expected
note (`NoteDigest`); that instance's run at the LLVM profile the recorded profile selects gives a
BIR carrier and output, and at every replay context the environment identifies and every native
build the verifier read, the receipt passes the receipt envelope, the evidence graph and the
admission of SSA-pass nodes in both graphs at the selected run (`ReceiptSSAPassAdmission`), and its
certificate passes `RegistryLLVMPreLinkChecks` whenever its tool pins pass `ToolPinsMatch`. -/
theorem soundLLVM {registry : ClaimRegistry} {i : LLVMInputs} (passed : checkLLVM registry i = true) :
    ∃ r, Records.receiptFile.readBounded Records.within i.receipt = some r ∧
    ∃ sel, Driver.selectClaim registry i.key
        ⟨Premises.RegistryLLVMProfile r.certificate.profile, rfl⟩ r.certificate.claim = .ok sel ∧
    Attested r ∧ ProductionProfile llvmRoles r.certificate.profile r.certificate.tools ∧
    r.certificate.profile.target = i.target ∧
    NoteDigest r.certificate r.certificateDigest .llvm r.note ∧
    ∃ bir output,
      ∀ (ctx : ReplayContext), IdentityOf ctx i.env →
      ∀ (build : Premises.RegistryLLVMBuild) (exe : ByteArray), ReadsLLVMBuild i.toLLVMBuildInputs build exe →
        ReceiptEnvelope ctx exe r ∧ ReceiptGraphChecks r ∧
        ReceiptSSAPassAdmission sel.inst sel.profile i.input r ∧
        (ToolPinsMatch ctx r.certificate →
          RegistryLLVMPreLinkChecks ctx i.input i.manifest r.certificate sel bir output build) := by
  obtain ⟨r, decoded, sel, selected, bir, output, ran, checks, admitted⟩ := checkLLVM_sound passed
  obtain ⟨envelope, attested, graph, identity, project, production, target, lowering, birDigest, inputs, links,
    note⟩ := checks
  exact ⟨r, decoded, sel, selected, attested, production, target, note.digest, bir, output,
    fun ctx env_id build exe reads => ⟨envelope.envelope env_id reads.2.2.2, graph, admitted, fun pins =>
      registryLLVMPreLinkChecks_of envelope.1 identity project lowering birDigest inputs links ran
        (Driver.selectClaim_ok selected).2.2.1.symm env_id reads pins⟩⟩

/-! ## Refusal certificates -/

/-- What the verifier hands the refusal term besides the certificate: the backend and target of
the build it verifies, the loaded source, the root manifest's bytes, the replay environment and, for a
stack-policy refusal after linking, the refused image's bytes. -/
structure RefusalBuildInputs where
  backend : Interfaces.BackendKind
  target : Backend.LCB.Target
  input : Stages.Input
  manifest : Option ByteArray
  env : Environment
  image : Option ByteArray := none

/-- What the verifier hands the refusal term: the build's inputs and the refusal certificate file's
bytes. -/
structure RefusalInputs extends RefusalBuildInputs where
  file : List UInt8

/-- The evidence digest a refusal certificate records for its replayed refusal: the digest of the
canonical encoding of the recorded stage and refusal, which the term replays (`replayRefusal`). -/
def refusalEvidence (c : RefusalCertificate) : Option (Digest .evidence) :=
  Digest.shaList .evidence (Canonical.encode (c.stage, c.refusal))

/-- The refusal replayed through the sparse parse, in `concrete build`'s order
(`Driver.KernelEval.phasesSparse`): at a `shared` stage the source stage refuses with the refusal; at a
target stage the source stage admits and the target phase at the recorded profile fails at the recorded stage
with the refusal; at a stack-policy stage both succeed and so does LCB's body assembly, the image's digest is
the recorded one, and the policy, recomputed from the manifest and the image, refuses with the refusal. The
native jobs `concrete build` runs between the assembly and the policy are not replayed, so the replay does
not show that they succeed or that they link this image. -/
def replayRefusal (input : Stages.Input) (manifest image : Option ByteArray) : RefusalStage → Refusal → Bool
  | .shared, refusal =>
    Driver.KernelEval.phasesSparse (Driver.sourceProfile .lcb).1 input == some (.error refusal)
  | .target profile stage, refusal =>
    Driver.KernelEval.phasesSparse profile input == some (.ok (.error (stage, refusal)))
  | .stack profile digest, refusal =>
    decide (image.map (Digest.sha .executable) = digest.map some) &&
      Driver.stackPolicyRefusal manifest profile.backendTarget profile.backend image == some refusal &&
      Driver.KernelEval.phasesSparse profile input == some (.ok (.ok none))

theorem replayRefusal_sound {input : Stages.Input} {manifest image : Option ByteArray}
    {stage : RefusalStage} {refusal : Refusal}
    (replayed : replayRefusal input manifest image stage refusal = true) :
    RegistryRefusalAt input manifest image stage refusal := by
  cases stage with
  | shared => exact Driver.KernelEval.source_refusal_of_sparse (beq_iff_eq.mp replayed)
  | target profile stage => exact Driver.KernelEval.target_refusal_of_sparse (beq_iff_eq.mp replayed)
  | stack profile digest =>
    simp only [replayRefusal, Bool.and_eq_true, decide_eq_true_eq, beq_iff_eq] at replayed
    exact ⟨Driver.KernelEval.target_ok_of_sparse replayed.2, replayed.1.1, replayed.1.2⟩

instance (manifest : Option ByteArray) (identity : Driver.Project.ManifestIdentity)
    (version : ConcreteSpec.Project.LanguageRulesVersion) (stage : RefusalStage) :
    Decidable (stage.ProjectMatches manifest identity version) :=
  match stage with
  | .shared => inferInstanceAs (Decidable (_ = _))
  | .target _ _ | .stack _ _ => inferInstanceAs (Decidable (Certificate.ProjectMatches _ _ _ _ _))

/-- The evidence graph of a refusal certificate whose refusal evidence digest is `d`: one refusal node,
`compilerChecked` at every stage, since the producer is compiled code and no kernel runs. -/
def refusalGraph (d : Digest .evidence) : List EvidenceNode :=
  [⟨0, .refusal, .compilerChecked d, []⟩]

/-- The one-node refusal graph is ordered, has only refusal nodes, and records compiler-checked evidence of
`d` for the refusal. -/
theorem refusalGraph_checks (d : Digest .evidence) :
    OrderedGraph (refusalGraph d) ∧ (∀ node ∈ refusalGraph d, node.obligation = .refusal) ∧
    HasEvidence (refusalGraph d) .refusal (.compilerChecked d) :=
  ⟨by simp [OrderedGraph, refusalGraph], by simp [refusalGraph],
    ⟨_, List.mem_singleton_self _, rfl, rfl⟩⟩

/-- The recorded stage is one `concrete build --backend i.backend` on `i.target` can record
(`RefusalStage.Selects`) at the SSA work limit and image stack budget its profile records, which
`RefusalStage.ProjectMatches` binds to the project's: the source stage, or a target-phase or
stack-policy stage at the production profile of the verifier's backend and target. -/
def StageSelected (i : RefusalBuildInputs) : RefusalStage → Prop
  | .shared => True
  | .target profile _ | .stack profile _ =>
    profile = Driver.productionProfile i.backend i.target profile.maxSSAWork profile.maxImageStackBytes

instance (i : RefusalBuildInputs) (stage : RefusalStage) : Decidable (StageSelected i stage) :=
  match stage with
  | .shared => inferInstanceAs (Decidable True)
  | .target _ _ | .stack _ _ => inferInstanceAs (Decidable (_ = _))

/-- What the refusal term checks of a decoded certificate, besides the replay: the format, the
identity, an evidence graph that is exactly the one compiler-checked node of the replayed refusal
(`refusalGraph`; the term accepts no other evidence, as for receipts, `Attested`), the project, and a stage
the verifier's backend and target select. -/
def RefusalChecks (i : RefusalBuildInputs) (c : RefusalCertificate) : Prop :=
  c.schemaVersion = Evidence.Records.format ∧
  IdentityChecks i.env i.input c.identity ∧
  (∃ d, refusalEvidence c = some d ∧ c.evidenceGraph = refusalGraph d) ∧
  c.stage.ProjectMatches i.manifest c.identity.manifest c.identity.languageRules ∧
  StageSelected i c.stage

instance RefusalChecks.decidable (i : RefusalBuildInputs) (c : RefusalCertificate) :
    Decidable (RefusalChecks i c) :=
  match evidence : refusalEvidence c with
  | none => .isFalse (fun ⟨_, _, ⟨_, recorded, _⟩, _⟩ => by rw [evidence] at recorded; cases recorded)
  | some d =>
    decidable_of_iff (c.schemaVersion = Evidence.Records.format ∧ IdentityChecks i.env i.input c.identity ∧
        c.evidenceGraph = refusalGraph d ∧
        c.stage.ProjectMatches i.manifest c.identity.manifest c.identity.languageRules ∧
        StageSelected i c.stage)
      ⟨fun ⟨a, b, g, h⟩ => ⟨a, b, ⟨d, evidence, g⟩, h⟩,
       fun ⟨a, b, ⟨d', same, g⟩, h⟩ =>
        ⟨a, b, by rw [evidence] at same; cases same; exact g, h⟩⟩

/-- A stage the verifier's backend and target select, matching the project, is a stage that
`concrete build` selects at the project's effective SSA work limit and image stack budget. -/
theorem StageSelected.selects {i : RefusalBuildInputs} {stage : RefusalStage}
    {identity : Driver.Project.ManifestIdentity} {version : ConcreteSpec.Project.LanguageRulesVersion}
    (selected : StageSelected i stage) (project : stage.ProjectMatches i.manifest identity version) :
    ∃ work stack, (manifestSelection i.manifest).map (·.2.2) = some (work, stack) ∧
      stage.Selects i.backend i.target work stack := by
  cases stage with
  | shared =>
    change (manifestSelection i.manifest).map (fun s => (s.1, s.2.1)) = some (identity, version) at project
    cases resolved : manifestSelection i.manifest with
    | none => rw [resolved] at project; cases project
    | some s => exact ⟨s.2.2.1, s.2.2.2, rfl, trivial⟩
  | target profile _ | stack profile _ =>
    have resolved : manifestSelection i.manifest =
      some (identity, version, profile.maxSSAWork, profile.maxImageStackBytes) := project
    exact ⟨profile.maxSSAWork, profile.maxImageStackBytes, by rw [resolved]; rfl, selected⟩

/-- **The refusal checks of a certificate file read by `read`** (`checkRefusal` reads within the
record limits). Decode the file, check (`RefusalChecks`, which binds the recorded stage's backend and
target to the verifier's) and only then replay the refusal at its recorded stage and profile
(`replayRefusal`, which runs the compiler): the checks are cheap, the replay is not. -/
def checkRefusalWith (read : List UInt8 → Option RefusalCertificate) (i : RefusalInputs) : Bool :=
  match read i.file with
  | none => false
  | some c =>
    @decide _ (RefusalChecks.decidable i.toRefusalBuildInputs c) && replayRefusal i.input i.manifest i.image c.stage c.refusal

/-- **The refusal term**: `checkRefusalWith` the certificate read within the record limits. -/
def checkRefusal (i : RefusalInputs) : Bool :=
  checkRefusalWith (Records.refusalFile.readBounded Records.within) i

/-- The limits guard the refusal term. -/
theorem checkRefusal_eq_within (i : RefusalInputs) :
    checkRefusal i = (Records.within i.file && checkRefusalWith Records.refusalFile.read i) := by
  unfold checkRefusal checkRefusalWith Wire.Codec.readBounded
  cases Records.within i.file <;> rfl

/-- **`RegistryRefusalChecks` from the checks' parts**: a certificate in the library's format whose
identity the term accepts, whose evidence graph is the one node of `d`, whose
project matches its stage and whose refusal replays at its stage passes at every replay context
the environment identifies, under every evidence reader that reads `d` as that replay. -/
theorem registryRefusalChecks_of {i : RefusalBuildInputs} {c : RefusalCertificate} {d : Digest .evidence}
    (version : c.schemaVersion = Evidence.Records.format) (identity : IdentityChecks i.env i.input c.identity)
    (graph : c.evidenceGraph = refusalGraph d)
    (project : c.stage.ProjectMatches i.manifest c.identity.manifest c.identity.languageRules)
    (replayed : RegistryRefusalAt i.input i.manifest i.image c.stage c.refusal)
    {ctx : ReplayContext} (env_id : IdentityOf ctx i.env)
    {read : Digest .evidence → Prop → Prop} (reading : read d (RegistryRefusalAt i.input i.manifest i.image c.stage c.refusal)) :
    RegistryRefusalChecks read ctx i.input i.manifest i.image c :=
  let ⟨ordered, refusals, node⟩ := refusalGraph_checks d
  ⟨version, identity.matches env_id, graph ▸ ordered, ⟨d, graph ▸ node, replayed, reading⟩,
    graph ▸ refusals, project⟩

/-- **Refusal replay soundness.** A passing check decodes the file within the record limits to a refusal
certificate whose refusal the registered driver gives at the recorded stage and profile
(`RegistryRefusalAt`), which is what `concrete build` with the verifier's backend and target refuses at
the project's effective SSA work limit and image stack budget (`Certificate.BuildRefuses`: what it
refuses before the stack policy, or, when that is nothing, the stack policy's refusal of the verifier's
image), and at every replay context the environment identifies, the certificate passes
`RegistryRefusalChecks` for every evidence reader that reads its recorded refusal evidence digest
(`refusalEvidence`) as that replay. -/
theorem soundRefusal {i : RefusalInputs} (passed : checkRefusal i = true) :
    ∃ c, Records.refusalFile.readBounded Records.within i.file = some c ∧
      RegistryRefusalAt i.input i.manifest i.image c.stage c.refusal ∧
      (∃ work stack, (manifestSelection i.manifest).map (·.2.2) = some (work, stack) ∧
        BuildRefuses i.input i.manifest i.image i.backend i.target work stack c.refusal) ∧
      ∃ d, refusalEvidence c = some d ∧ c.evidenceGraph = refusalGraph d ∧
      ∀ (ctx : ReplayContext), IdentityOf ctx i.env →
      ∀ (read : Digest .evidence → Prop → Prop), read d (RegistryRefusalAt i.input i.manifest i.image c.stage c.refusal) →
        RegistryRefusalChecks read ctx i.input i.manifest i.image c := by
  unfold checkRefusal checkRefusalWith at passed
  split at passed
  · cases passed
  · rename_i c decoded
    obtain ⟨checks, replayed⟩ := Bool.and_eq_true_iff.mp passed
    obtain ⟨version, identity, ⟨d, evidence, graph⟩, project, selected⟩ :=
      @of_decide_eq_true _ (RefusalChecks.decidable i.toRefusalBuildInputs c) checks
    have at_ := replayRefusal_sound replayed
    obtain ⟨work, stack, limits, selects⟩ := selected.selects project
    exact ⟨c, decoded, at_, ⟨work, stack, limits, at_.build selects⟩, d, evidence, graph, fun _ env_id _ reading =>
      registryRefusalChecks_of version identity graph project at_ env_id reading⟩

end Concrete.Evidence.Replay

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- the replay controls unfold `kernelBody`, `ReceiptFieldChecks` and `Admits`, so their equation
-- lemmas are realized here.
#guard_msgs (drop info) in #print axioms Concrete.Evidence.Replay.ReceiptFieldChecks.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Evidence.Replay.Admits.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Evidence.Replay.kernelBody.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Evidence.Replay.kernelBody.eq_2
#guard_msgs (drop info) in #print axioms Concrete.Evidence.Replay.kernelBody._sparseCasesOn_3.else_eq
