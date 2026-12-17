import Concrete.Native.Receipt

/-!
# The term `concrete verify` has the kernel check (R-0743 step 7d.4)

`concrete verify OUTPUT-DIRECTORY SOURCE.con` reads a published build and has the Lean kernel check,
for each backend whose receipt the directory holds, the declaration `Verify.lcb p = true` or
`Verify.llvm p = true`, where `p` is what it read (`LCBRead`, `LLVMRead`) given to the kernel as
literals: every file's bytes as a list of chunks of at most `chunkWidth` bytes, each one natural
number and a length (`Blob`, `Chunk`), the source path, and the verifier's target. The kernel evaluates the term, and the verdict on the term is the kernel's.
What the compiled executable computed and the term takes as given is listed under "What acceptance
establishes" below: the files' bytes, the native digests, and the environment's compiler and
specification digests. The command is `Concrete.Native.VerifyCommand`; after the kernel accepts a
backend's term it also reproduces the backend's publication in compiled code
(`Concrete.Native.Reproduce`), which covers the files this term does not re-derive, and has the kernel
check the published LCB image that has an image-validated receipt (`Concrete.Native.VerifyLcbImage`).

The term, on LCB (`lcb`):

1. **Read** (`LCBRead.inputs`): load the source at its path (`Stages.Input.load`), and form the
   replay environment from the verifier's executable digest (`Receipt.environment`'s form) and the
   native digests the verifier computed of the published `lcb_body.o`, `lcb_rt.o` and `lcb.exe` and
   of the link inputs (`Replay.NativeDigests`). The kernel hashes the source, the manifest and the
   assembly or modules; it decodes the receipt (step 2) and compares the certificate file with an
   encoding (step 4), hashing neither.
2. **Replay** (`Replay.check` under the receipts' registration `Receipt.registry`, at Slice 0's
   checked route and the verifier's target): decode the receipt within the record limits, rerun
   the registered compiler on the source, and check the run's carrier digests and the digests of
   the published `lcb_body.s` and `lcb_rt.s`, each against the receipt's recorded field
   (`Replay.Checks`); only on the verified LCB path does the kernel also assemble the run's output
   and compare the published body assembly with it byte for byte (`Replay.kernelBody`); and the
   production profile
   (`Certificate.ProductionProfile`: the BIR-slot and image-stack bounds, and one pinned invocation
   for each handoff role of the plan, in order, `Certificate.lcbRoles`). The kernel checks the
   pins' invocations and roles, not the tool binaries' recorded digests: the compiled reproduction
   compares the published pins with the loaded policy's pins (`Reproduce.check`).
3. **Published carriers** (`Receipt.lcbCarriers`): the published `lcb_rt.ssa` has the receipt's
   runtime-input digest, which step 2 checks against the run's runtime input.
4. **Certificate file**: the published `lcb.certificate` is exactly the record file of the
   receipt's certificate.

`llvm` is the same with `Replay.checkLLVM` and `Receipt.llvmCarriers` (`component.ll` and
`launcher.ll`).

**What acceptance establishes.** `lcb_check` and `llvm_check`: the replay term holds of the inputs
`p` determines, so `Replay.sound` and `Replay.soundLLVM` apply. `lcb_reads` and `llvm_reads`: a
build whose assemblies are the files read and whose objects, link inputs and image have the
verifier's digests is read by the verifier (`Replay.ReadsBuild`, `Replay.ReadsLLVMBuild`).
`lcb_carriers` and `llvm_carriers`: the published `lcb_rt.ssa`, `component.ll` and `launcher.ll`
have the digests of the run's runtime input and modules, and the certificate file is the receipt's
certificate. That the files the kernel was given are the published files is the file-reading
clause of `P_lean_runtime`, with the verifier's encoding into literals (`Blob.of`, inverted by
`Blob.bytes_of`) under `P_lean_compiler`. That the native digests are `Digest.sha` of the
published objects, link inputs and image is compiled hashing (`P_lean_runtime` with
`P_lean_compiler`; gap item 9 of `docs/compiler/STAGE_INTERFACES.md`): the kernel hashes about
270 bytes a second at about 0.7 GB per kilobyte (measured: the 8,288-byte `lcb.exe` of
`tests/slice0/answer.con` took 30 s and 5.5 GB), which a budget for every build cannot cover. That
the environment's digests identify the library whose kernel checks the term is `P_replay_identity`:
the compiler digest is `Digest.sha .compiler` of the verifier's executable and the specification
digest is `Digest.sha .spec` of the manifest of the library files the verifier copies and then
imports from that copy (`Native.Library`), both computed by compiled code, so a library refreshed without relinking, or an
executable rebuilt from other sources, records other digests than the build did.

What the term does not re-derive: on `x86_64-linux` and `aarch64-linux`, `Replay.check` accepts the
published `lcb_body.s` and, on every target, `lcb_rt.s` by the receipt's digests rather than
re-deriving them, because the pinned LCB backend keeps its state in `Std.HashMap`, which the kernel
does not reduce (gap list of `docs/compiler/STAGE_INTERFACES.md`). `concrete verify` re-derives
both in compiled code and compares bytes (`Reproduce.lcb_body`, `Reproduce.lcb_lowered`), under
`P_lean_compiler`.
-/

namespace Concrete.Native.Verify

open Concrete.Certificate Concrete.Evidence ImageTheorem

/-- The width of a chunk of bytes handed to the kernel as one literal. -/
def chunkWidth : Nat := 64

/-- At most `chunkWidth` bytes handed to the kernel as one natural-number literal: the bytes in
base 256, least significant first, and their count. -/
structure Chunk where
  length : Nat
  value : Nat

/-- Bytes handed to the kernel as literals: their chunks of `chunkWidth` bytes, in order (the last
may be shorter). Each chunk's literal is at most 64 bytes, so the kernel and the verifier encode and
decode a blob in time linear in its length. -/
structure Blob where
  chunks : List Chunk

/-- The bytes of `length` base-256 digits of `value`, least significant first. -/
def bytesOf : Nat → Nat → List UInt8
  | 0, _ => []
  | length + 1, value => UInt8.ofNat (value % 256) :: bytesOf length (value / 256)

def Blob.bytes (b : Blob) : List UInt8 := b.chunks.flatMap fun c => bytesOf c.length c.value

def Blob.array (b : Blob) : ByteArray := ⟨b.bytes.toArray⟩

/-- The value of bytes in base 256, least significant first. -/
def valueOf : List UInt8 → Nat
  | [] => 0
  | b :: rest => b.toNat + 256 * valueOf rest

/-- The chunk of at most `chunkWidth` bytes. -/
def Chunk.of (bytes : List UInt8) : Chunk := ⟨bytes.length, valueOf bytes⟩

/-- Bytes in groups of `chunkWidth`, in order. -/
def groups (bytes : List UInt8) : List (List UInt8) :=
  if bytes = [] then [] else bytes.take chunkWidth :: groups (bytes.drop chunkWidth)
termination_by bytes.length
decreasing_by
  cases bytes with
  | nil => contradiction
  | cons _ _ => simp only [List.length_drop, List.length_cons, chunkWidth]; omega

theorem flatten_groups (bytes : List UInt8) : (groups bytes).flatten = bytes := by
  fun_induction groups bytes <;> simp_all

/-- The blob of `bytes`. -/
def Blob.of (bytes : List UInt8) : Blob := ⟨(groups bytes).map Chunk.of⟩

/-- A chunk's literal gives its bytes back. -/
theorem bytesOf_valueOf (bytes : List UInt8) : bytesOf bytes.length (valueOf bytes) = bytes := by
  induction bytes with
  | nil => rfl
  | cons b rest ih =>
    simp only [List.length_cons, valueOf, bytesOf, List.cons.injEq]
    have lt := b.toNat_lt
    constructor
    · rw [Nat.add_mul_mod_self_left, Nat.mod_eq_of_lt lt]
      exact UInt8.ofNat_toNat
    · rw [Nat.add_mul_div_left _ _ (by decide), Nat.div_eq_of_lt lt, Nat.zero_add]
      exact ih

/-- **The literal encoding loses nothing**: the blob of any bytes gives them back. -/
theorem Blob.bytes_of (bytes : List UInt8) : (Blob.of bytes).bytes = bytes := by
  unfold Blob.of Blob.bytes
  conv => rhs; rw [← flatten_groups bytes]
  rw [List.flatMap_map, List.flatMap_def]
  congr 1
  conv => rhs; rw [← List.map_id (groups bytes)]
  exact List.map_congr_left fun g _ => bytesOf_valueOf g

/-- A digest given as bytes: exactly `digestWidth` of them. -/
def digestOf (d : DigestDomain) (b : Blob) : Option (Digest d) :=
  if h : b.array.size = digestWidth then some ⟨b.array, h⟩ else none

/-- The verifier's replay environment: its executable's compiler and specification digests (the
form of `Receipt.environment`), no replay command and `Receipt.executionTrust`. -/
def environmentOf (compiler spec : Blob) : Option Replay.Environment := do
  pure ⟨← digestOf .compiler compiler, ← digestOf .spec spec, [], Receipt.executionTrust⟩

/-- The source the verifier loaded, at its path. -/
def inputOf (path : String) (source : Blob) : Option Stages.Input :=
  (Stages.Input.load path source.array).toOption

/-! ## LCB -/

/-- What `concrete verify` reads of a published LCB build, and its own target and digests. -/
structure LCBRead where
  target : Backend.LCB.Target
  sourcePath : String
  source : Blob
  manifest : Option Blob
  compiler : Blob
  spec : Blob
  receipt : Blob
  certificate : Blob
  body : Blob
  runtimeInput : Blob
  runtimeAssembly : Blob
  bodyObject : Blob
  runtimeObject : Blob
  linkInputs : List Blob
  executable : Blob

/-- The native digests the verifier computed, each exactly `digestWidth` bytes. -/
def LCBRead.native (p : LCBRead) : Option Replay.NativeDigests := do
  pure ⟨← digestOf .objectFile p.bodyObject, ← digestOf .objectFile p.runtimeObject,
    ← p.linkInputs.mapM (digestOf .linkInput), ← digestOf .executable p.executable⟩

/-- The LCB replay term's inputs: Slice 0's checked route at the verifier's target. -/
def LCBRead.inputs (p : LCBRead) : Option Replay.Inputs := do
  pure ⟨⟨⟨ConcreteSpec.StageInterface.slice0, .checked, p.target, ← inputOf p.sourcePath p.source,
    p.manifest.map Blob.array, p.runtimeAssembly.array, ← environmentOf p.compiler p.spec, ← p.native⟩,
    p.body.array⟩, p.receipt.bytes⟩

/-- The checks of the published files beside the replay term: `lcb_rt.ssa` (`Receipt.lcbCarriers`)
and the certificate file. -/
def LCBRead.published (p : LCBRead) (r : Receipt) : Bool :=
  Receipt.lcbCarriers r p.runtimeInput.bytes &&
    decide (p.certificate.bytes = Records.certificateFile.encode r.certificate)

/-- **The LCB term `concrete verify` has the kernel check.** -/
def lcb (p : LCBRead) : Bool :=
  match p.inputs with
  | none => false
  | some i =>
    Replay.check Receipt.registry i &&
      match Records.receiptFile.readBounded Records.within i.receipt with
      | some r => p.published r
      | none => false

/-- An accepted LCB term is the replay term on the inputs the read determines. -/
theorem lcb_check {p : LCBRead} (accepted : lcb p = true) :
    ∃ i, p.inputs = some i ∧ Replay.check Receipt.registry i = true := by
  unfold lcb at accepted
  split at accepted
  · cases accepted
  · rename_i i hi
    exact ⟨i, hi, (Bool.and_eq_true_iff.mp accepted).1⟩

/-- **The verifier read the build**: every LCB build whose body and runtime assembly are the files
read and whose objects and image have the verifier's digests is read by the verifier
(`Replay.ReadsBuild`). -/
theorem lcb_reads {p : LCBRead} {i : Replay.Inputs} (read : p.inputs = some i)
    {b : Premises.RegistryLCBBuild} {exe : ByteArray} (body : b.bodyAssembly = p.body.array)
    (runtime : b.runtimeAssembly = p.runtimeAssembly.array)
    (bodyObject : Digest.sha .objectFile b.bodyObject = digestOf .objectFile p.bodyObject)
    (runtimeObject : Digest.sha .objectFile b.runtimeObject = digestOf .objectFile p.runtimeObject)
    (executable : Digest.sha .executable exe = digestOf .executable p.executable) :
    Replay.ReadsBuild i.toBuildInputs b exe := by
  simp only [LCBRead.inputs, LCBRead.native, bind, Option.bind_eq_some_iff, pure,
    Option.some.injEq] at read
  obtain ⟨input, -, env, -, native, ⟨bo, hbo, ro, hro, links, -, x, hx, rfl⟩, rfl⟩ := read
  exact ⟨body, runtime, bodyObject.trans hbo, runtimeObject.trans hro, executable.trans hx⟩

/-- **The published carriers are the run's**: an accepted LCB term decodes the receipt the replay
term checked; at the selected run the published `lcb_rt.ssa` has the digest of the run's runtime
input, and the certificate file is the record file of the receipt's certificate. -/
theorem lcb_carriers {p : LCBRead} (accepted : lcb p = true) :
    ∃ i, p.inputs = some i ∧
    ∃ r, Records.receiptFile.readBounded Records.within i.receipt = some r ∧
    ∃ sel, Driver.selectClaim Receipt.registry i.key
        ⟨Premises.RegistryLCBProfile r.certificate.profile, rfl⟩ r.certificate.claim = .ok sel ∧
    ∃ bir output, InstanceRunAt sel.inst sel.profile i.input bir output ∧
      (∃ d, Digest.shaList .runtimeInput p.runtimeInput.bytes = some d ∧
        Digest.shaList .runtimeInput output.runtimeInput.data.toList = some d) ∧
      p.certificate.bytes = Records.certificateFile.encode r.certificate := by
  obtain ⟨i, hi, checked⟩ := lcb_check accepted
  obtain ⟨r, decoded, sel, selected, bir, output, ran, -, checks, -⟩ := Replay.check_sound checked
  unfold lcb at accepted
  rw [hi] at accepted
  dsimp only at accepted
  rw [decoded] at accepted
  obtain ⟨-, published⟩ := Bool.and_eq_true_iff.mp accepted
  obtain ⟨carriers, certificate⟩ := Bool.and_eq_true_iff.mp published
  refine ⟨i, hi, r, decoded, sel, selected, bir, output, ran, ?_, of_decide_eq_true certificate⟩
  have inputs := checks.2.2.2.2.2.2.2.2.2.1
  unfold Receipt.lcbCarriers at carriers
  revert inputs carriers
  cases r.certificate.inputs with
  | llvm _ => intro _ inputs; cases inputs
  | lcb l =>
    intro carriers inputs
    exact ⟨_, of_decide_eq_true carriers, inputs.2.2.2.2.2.1⟩

/-! ## LLVM -/

/-- What `concrete verify` reads of a published LLVM build, and its own target and digests. -/
structure LLVMRead where
  target : Backend.LCB.Target
  sourcePath : String
  source : Blob
  manifest : Option Blob
  compiler : Blob
  spec : Blob
  receipt : Blob
  certificate : Blob
  component : Blob
  launcher : Blob
  componentObject : Blob
  launcherObject : Blob
  linkInputs : List Blob
  executable : Blob

/-- The native digests the verifier computed, each exactly `digestWidth` bytes. -/
def LLVMRead.native (p : LLVMRead) : Option Replay.LLVMNativeDigests := do
  pure ⟨← digestOf .objectFile p.componentObject, ← digestOf .objectFile p.launcherObject,
    ← p.linkInputs.mapM (digestOf .linkInput), ← digestOf .executable p.executable⟩

/-- The LLVM replay term's inputs: Slice 0's checked route at the verifier's target. -/
def LLVMRead.inputs (p : LLVMRead) : Option Replay.LLVMInputs := do
  pure ⟨⟨ConcreteSpec.StageInterface.slice0, .checked, p.target, ← inputOf p.sourcePath p.source,
    p.manifest.map Blob.array, ← environmentOf p.compiler p.spec, ← p.native⟩, p.receipt.bytes⟩

/-- The checks of the published files beside the replay term: `component.ll` and `launcher.ll`
(`Receipt.llvmCarriers`) and the certificate file. -/
def LLVMRead.published (p : LLVMRead) (r : Receipt) : Bool :=
  Receipt.llvmCarriers r p.component.bytes p.launcher.bytes &&
    decide (p.certificate.bytes = Records.certificateFile.encode r.certificate)

/-- **The LLVM term `concrete verify` has the kernel check.** -/
def llvm (p : LLVMRead) : Bool :=
  match p.inputs with
  | none => false
  | some i =>
    Replay.checkLLVM Receipt.registry i &&
      match Records.receiptFile.readBounded Records.within i.receipt with
      | some r => p.published r
      | none => false

/-- An accepted LLVM term is the LLVM replay term on the inputs the read determines. -/
theorem llvm_check {p : LLVMRead} (accepted : llvm p = true) :
    ∃ i, p.inputs = some i ∧ Replay.checkLLVM Receipt.registry i = true := by
  unfold llvm at accepted
  split at accepted
  · cases accepted
  · rename_i i hi
    exact ⟨i, hi, (Bool.and_eq_true_iff.mp accepted).1⟩

/-- **The verifier read the build** (`Replay.ReadsLLVMBuild`): every LLVM build whose objects,
link inputs and image have the verifier's digests is read by the verifier. -/
theorem llvm_reads {p : LLVMRead} {i : Replay.LLVMInputs} (read : p.inputs = some i)
    {b : Premises.RegistryLLVMBuild} {exe : ByteArray}
    (componentObject : Digest.sha .objectFile b.componentObject = digestOf .objectFile p.componentObject)
    (launcherObject : Digest.sha .objectFile b.launcherObject = digestOf .objectFile p.launcherObject)
    (links : b.linkInputs.mapM (Digest.sha .linkInput) = p.linkInputs.mapM (digestOf .linkInput))
    (executable : Digest.sha .executable exe = digestOf .executable p.executable) :
    Replay.ReadsLLVMBuild i.toLLVMBuildInputs b exe := by
  simp only [LLVMRead.inputs, LLVMRead.native, bind, Option.bind_eq_some_iff, pure,
    Option.some.injEq] at read
  obtain ⟨input, -, env, -, native, ⟨co, hco, lo, hlo, ls, hls, x, hx, rfl⟩, rfl⟩ := read
  exact ⟨componentObject.trans hco, launcherObject.trans hlo, links.trans hls, executable.trans hx⟩

/-- **The published carriers are the run's**: at the selected run the published `component.ll`
and `launcher.ll` have the digests of the modules the run renders (`LLVMInput.bytesAt`), and the
certificate file is the record file of the receipt's certificate. -/
theorem llvm_carriers {p : LLVMRead} (accepted : llvm p = true) :
    ∃ i, p.inputs = some i ∧
    ∃ r, Records.receiptFile.readBounded Records.within i.receipt = some r ∧
    ∃ sel, Driver.selectClaim Receipt.registry i.key
        ⟨Premises.RegistryLLVMProfile r.certificate.profile, rfl⟩ r.certificate.claim = .ok sel ∧
    ∃ bir output, InstanceRunAt sel.inst sel.profile i.input bir output ∧
      (∃ d, Digest.shaList .llvmModule p.component.bytes = some d ∧
        Digest.shaList .llvmModule (output.bytesAt .component).data.toList = some d) ∧
      (∃ d, Digest.shaList .llvmModule p.launcher.bytes = some d ∧
        Digest.shaList .llvmModule (output.bytesAt .launcher).data.toList = some d) ∧
      p.certificate.bytes = Records.certificateFile.encode r.certificate := by
  obtain ⟨i, hi, checked⟩ := llvm_check accepted
  obtain ⟨r, decoded, sel, selected, bir, output, ran, checks, -⟩ := Replay.checkLLVM_sound checked
  unfold llvm at accepted
  rw [hi] at accepted
  dsimp only at accepted
  rw [decoded] at accepted
  obtain ⟨-, published⟩ := Bool.and_eq_true_iff.mp accepted
  obtain ⟨carriers, certificate⟩ := Bool.and_eq_true_iff.mp published
  have inputs := checks.2.2.2.2.2.2.2.2.2.1
  unfold Receipt.llvmCarriers at carriers
  refine ⟨i, hi, r, decoded, sel, selected, bir, output, ran, ?_⟩
  revert inputs carriers
  cases r.certificate.inputs with
  | lcb _ => intro _ inputs; cases inputs
  | llvm l =>
    intro carriers inputs
    obtain ⟨component, launcher⟩ := Bool.and_eq_true_iff.mp carriers
    exact ⟨⟨_, of_decide_eq_true component, inputs.1⟩, ⟨_, of_decide_eq_true launcher, inputs.2.1⟩,
      of_decide_eq_true certificate⟩


/-! ## Naming a refusal

The kernel's verdict is a Boolean. After the kernel refuses a term, `concrete verify` evaluates
these in its compiled code to name a check the refused build fails: the first that fails in the
order listed here, which follows the conjuncts of `Replay.Checks`, `Replay.LLVMChecks` and the
published-file checks but is not the order in which the kernel reduces the term. They decide
nothing: acceptance is only the kernel's (`lcb`, `llvm`), they run only on a refusal, and a refused
build they pass is reported as "the compiled diagnosis names no failed check". -/

namespace Refusal

open Replay

/-- `.ok ()` when `holds`, otherwise `.error reason`. -/
private def require (holds : Bool) (reason : String) : Except String Unit :=
  if holds then .ok () else .error reason

/-- The first failing envelope, identity, project and profile check of a receipt, shared by both
backends (the conjuncts of `Replay.Checks` and `Replay.LLVMChecks` before the backend's inputs). -/
def common (roles : List ImageTheorem.ToolRole) (env : Environment) (executable : Digest .executable)
    (input : Stages.Input) (manifest : Option ByteArray) (target : Backend.LCB.Target) (r : Receipt) :
    Except String Unit := do
  let c := r.certificate
  require (decide (c.claim.format = Records.format)) "the receipt's record format is not this compiler's"
  require (decide (r.executable = executable))
    "the published executable does not have the receipt's executable digest"
  require (decide (Digest.shaList .preLinkCertificate (Wire.Canonical.encode c) = some r.certificateDigest))
    "the receipt's certificate digest is not its certificate's"
  require (decide (r.replay = env.commands ∧ r.executionTrust = env.executionTrust))
    "the receipt's replay commands or execution-trust list are not the verifier's"
  require (decide (Attested r)) "the receipt attests evidence this record format has no checker for"
  require (decide (ReceiptGraphChecks r)) "the receipt's evidence graph fails its checks"
  require (decide (Digest.shaList .source input.source.data.toList = some c.identity.source ∧
      c.identity.sourcePath = input.path)) "the receipt was recorded for another source"
  require (decide (c.identity.compiler = env.compiler))
    "the receipt was recorded by another concrete executable"
  require (decide (c.identity.spec = env.spec))
    "the receipt was recorded with another library than the one the kernel imported"
  require (decide (ProjectMatches manifest c.identity.manifest c.identity.languageRules
      c.profile.maxSSAWork c.policyMaxStackBytes))
    "the receipt's project (manifest, language rules or budgets) is not the source's"
  require (decide (c.profile.maxBIRSlots = Driver.productionBIRSlots ∧
      c.profile.maxImageStackBytes = Driver.productionImageStackBytes))
    "the receipt's profile is not the production profile"
  require (decide (c.tools.map (·.invocation) = c.profile.tools))
    "the receipt's tool pins are not its profile's tool invocations"
  require (decide (c.profile.tools.map (·.role) = roles))
    "the receipt's tool pins are not one pin for each handoff role of the backend's plan, in order"
  require (decide (c.profile.target = target)) "the receipt's target is not the verifier's"

/-- The first failing check of an LCB read, in the order of `lcb`. -/
def lcb (p : LCBRead) : Except String Unit := do
  let some i := p.inputs
    | .error "the source does not load at its path, or a digest the verifier computed is malformed"
  let some r := Records.receiptFile.readBounded Records.within i.receipt
    | .error "lcb.receipt does not decode within the record limits"
  require (decide (r.certificate.profile.target = i.target)) "the receipt's target is not the verifier's"
  let .ok sel := Driver.selectClaim Receipt.registry i.key
      ⟨Premises.RegistryLCBProfile r.certificate.profile, rfl⟩ r.certificate.claim
    | .error "the receipt's claim is not the registered claim of the LCB checked route"
  let some (.ok c) := Driver.KernelEval.carriersSparse (sel.inst.passes sel.profile) i.route
      (i.input.stageSourceFor i.slice)
    | .error "the registered compiler does not build the source at the receipt's profile"
  require (kernelBody (lcbPath i.target) c.output i.bodyAssemblyFile)
    "the published lcb_body.s is not the kernel's assembly of the run"
  common lcbRoles i.env i.native.executable i.input i.manifest i.target r
  require (decide (r.certificate.loweringPath = lcbPath r.certificate.profile.target))
    "the receipt's lowering path is not its target's"
  require (decide (Digest.shaList .bir (Wire.Canonical.encode c.bir) = some r.certificate.bir))
    "the receipt's BIR digest is not the run's"
  match r.certificate.inputs with
  | .llvm _ => .error "the LCB receipt records LLVM inputs"
  | .lcb l =>
    require (decide (Digest.shaList .assembly i.bodyAssemblyFile.data.toList = some l.bodyAssembly))
      "the published lcb_body.s does not have the receipt's body-assembly digest"
    require (decide (Digest.shaList .assembly i.runtimeAssemblyFile.data.toList = some l.runtimeAssembly))
      "the published lcb_rt.s does not have the receipt's runtime-assembly digest"
    require (decide (l.bodyObject = i.native.bodyObject ∧ l.runtimeObject = i.native.runtimeObject))
      "a published LCB object does not have the receipt's object digest"
  require (decide (r.certificate.orderedLinkInputs = i.native.linkInputs))
    "the link inputs do not have the receipt's link-input digests"
  require (decide (NoteDigestChecks r .lcb)) "the receipt's note digest is not its expected note's"
  -- The remaining conjuncts of `Checks`: the LCB inputs the run determines (revision, compiler
  -- identity, function, job, trap table, runtime input, claim evidence).
  require (@decide _ (Checks.decidable i.toBuildInputs r c.bir c.output))
    "the receipt's LCB inputs are not the run's"
  require (decide (Admits (ssaFieldsOf (sel.inst.passes sel.profile) c) r))
    "the receipt's SSA-pass evidence is not admitted against the run"
  require (Receipt.lcbCarriers r p.runtimeInput.bytes)
    "the published lcb_rt.ssa does not have the receipt's runtime-input digest"
  require (decide (p.certificate.bytes = Records.certificateFile.encode r.certificate))
    "lcb.certificate is not the receipt's certificate"

/-- The first failing check of an LLVM read, in the order of `llvm`. -/
def llvm (p : LLVMRead) : Except String Unit := do
  let some i := p.inputs
    | .error "the source does not load at its path, or a digest the verifier computed is malformed"
  let some r := Records.receiptFile.readBounded Records.within i.receipt
    | .error "llvm.receipt does not decode within the record limits"
  require (decide (r.certificate.profile.target = i.target ∧ r.certificate.loweringPath = .llvm))
    "the receipt's target or lowering path is not the verifier's LLVM build"
  let .ok sel := Driver.selectClaim Receipt.registry i.key
      ⟨Premises.RegistryLLVMProfile r.certificate.profile, rfl⟩ r.certificate.claim
    | .error "the receipt's claim is not the registered claim of the LLVM checked route"
  let some (.ok c) := Driver.KernelEval.carriersSparse (sel.inst.passes sel.profile) i.route
      (i.input.stageSourceFor i.slice)
    | .error "the registered compiler does not build the source at the receipt's profile"
  common llvmRoles i.env i.native.executable i.input i.manifest i.target r
  require (decide (Digest.shaList .bir (Wire.Canonical.encode c.bir) = some r.certificate.bir))
    "the receipt's BIR digest is not the run's"
  match r.certificate.inputs with
  | .lcb _ => .error "the LLVM receipt records LCB inputs"
  | .llvm l =>
    require (decide (l.componentObject = i.native.componentObject ∧
        l.launcherObject = i.native.launcherObject))
      "a published LLVM object does not have the receipt's object digest"
  require (decide (r.certificate.orderedLinkInputs = i.native.linkInputs))
    "the link inputs do not have the receipt's link-input digests"
  require (decide (NoteDigestChecks r .llvm)) "the receipt's note digest is not its expected note's"
  -- The remaining conjuncts of `LLVMChecks`: the module digests and the claim evidence.
  require (@decide _ (LLVMChecks.decidable i.toLLVMBuildInputs r c.bir c.output))
    "the receipt's LLVM inputs are not the run's"
  require (decide (Admits (ssaFieldsOf (sel.inst.passes sel.profile) c) r))
    "the receipt's SSA-pass evidence is not admitted against the run"
  require (Receipt.llvmCarriers r p.component.bytes p.launcher.bytes)
    "a published LLVM module does not have the receipt's module digest"
  require (decide (p.certificate.bytes = Records.certificateFile.encode r.certificate))
    "llvm.certificate is not the receipt's certificate"

end Refusal

end Concrete.Native.Verify
