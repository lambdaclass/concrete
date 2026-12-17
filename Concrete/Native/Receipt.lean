import Concrete.Native.Handoff
import Concrete.Driver.Build
import Concrete.Evidence.Produce

/-!
# The receipts `concrete build` publishes (R-0743 step 7d.4)

For each backend it builds, `concrete build` publishes `<backend>.receipt` and
`<backend>.certificate` beside the native outputs, in the same publication transaction
(`Native.publicationIO`): both are written into the stage before the inventory is checked, and
a failure of any part refuses the build and removes the stage, so nothing is published.

* **The receipt** is the record the producer returns (`Produce.lcbPublish`, `Produce.llvmReceipt`)
  under the receipts' registration (`registry`: the Slice 0 claims in the library's record format)
  for the claim of the selection's key (`claim`: Slice 0, the backend, the selection's route), at
  the production profile of the selection's target, SSA work limit and image stack budget (the manifest's
  `[policy] max-stack-bytes`, or the 8 MiB default) with the plan's tool
  invocations (`profile`), with the tool pins the accepted trace resolves (`pinsOf`), on the
  run's inputs: the exact source the selection loaded, the root manifest's exact bytes, the
  target, the published `lcb_rt.s` (LCB), the replay environment of the running executable
  (`environment`) and the digests of the traced native objects, link inputs and executable
  (`lcbNative`, `llvmNative`). Its file is `Records.receiptFile`'s encoding.
* **The certificate** is the receipt's pre-link certificate in its own record file
  (`Records.certificateFile`), so the certificate is available without the receipt.

Before the receipts are written the build refuses when the producer refuses, when the body the
producer assembled is not the published `lcb_body.s`, or when a published carrier the receipt
records only by digest (`lcb_rt.ssa`; `component.ll` and `launcher.ll`) does not have the recorded
digest (`lcbCarriers`, `llvmCarriers`). These are the checks `concrete verify` makes of the
published files beyond the checked replay terms.

**What is proved here.** The pins a build records are those its accepted trace resolves, so they
pass `ToolPinsMatch` with the trace's resolver (`pinsOf_toolPinsMatch`); the native digests are
those of the traced build, so the verifier's reading of the published build is `ReadsBuild` /
`ReadsLLVMBuild` of that build (`lcbNative_reads`, `llvmNative_reads`); and a published receipt
passes its checked replay term on the published files (`lcbReceipt_check`, `llvmReceipt_check`,
from the producer's completeness, `Produce.lcbPublish_check`, `Produce.llvmReceipt_check`).

**The replay environment** (`environment`). The compiler digest is `Digest.sha` of the running
executable's bytes, in the `compiler` domain, so a receipt names the exact executable that built
it. The specification digest is `Digest.sha`, in the `spec` domain, of the library the kernel
checks a replay in: the development CLI records the manifest of the library files `concrete verify`
copies and imports (`Native.Library.walk`); the installed package, which has no such library and no
verifier, records its executable's bytes again (`Native.executableEnvironment`). The
execution-trust list names the premises the CLI's own execution relies on (`executionTrust`).
The receipt records no replay command: a `ReplayCommand` pins a native tool invocation
(`ImageTheorem.ToolInvocation`, whose roles are the image theorem's tool slots), and `concrete
verify` is not one.
-/

open System

namespace Concrete.Native.Receipt

open Concrete.Certificate Concrete.Evidence ImageTheorem

/-- The registration of `concrete build`'s receipts and of `concrete verify`: the Slice 0 claims in
the library's record format (`Certificate.slice0Claims`), whose evidence reader reads nothing (a
Slice 0 receipt is driver-attested and records no kernel-checked evidence node). -/
def registry : ClaimRegistry := Certificate.slice0Claims ⟨fun _ _ => False⟩

/-- The claim of a Slice 0 key in the library's record format: the claim `registry` registers at
that key. -/
def claim (backend : Interfaces.BackendKind) (route : Interfaces.Route) : Driver.ClaimId :=
  Driver.slice0Claim Records.format ⟨ConcreteSpec.StageInterface.slice0, backend, route⟩

/-- **The receipts' registration selects the instance `concrete build` runs**: at every Slice 0 key
and profile, its claim selects the registered Slice 0 instance (`Driver.slice0Instance`), the
instance the CLI's own selection runs (`Driver.cliClaims_select`). -/
theorem registry_select (backend : Interfaces.BackendKind) (route : Interfaces.Route)
    (p : Driver.ProfileFor backend) :
    Driver.selectClaim registry ⟨ConcreteSpec.StageInterface.slice0, backend, route⟩ p
        (claim backend route) =
      .ok ⟨Driver.slice0Instance backend route, claim backend route, ⟨fun _ _ => False⟩⟩ := by
  cases backend <;> cases route <;> rfl

/-- The premises the execution of `concrete build` and `concrete verify` relies on: the kernel that
checks the replay, the Lean compiler that built the executable and the runtime that runs it
(`Concrete.PremiseCatalog`). -/
def executionTrust : List String := ["P_lean_kernel", "P_lean_compiler", "P_lean_runtime"]

/-- The replay environment of the executable whose bytes are `exe` and of the library whose bytes
are `library`: their digests as the compiler and specification identity, no replay command, and
`executionTrust`. -/
def environment (exe library : ByteArray) : Option Replay.Environment := do
  pure ⟨← Digest.sha .compiler exe, ← Digest.sha .spec library, [], executionTrust⟩

/-- The tool pins of `invocations`: each invocation with the digest of the executable bytes
`resolve` gives it, or `none` when one does not resolve. -/
def pinsOf (invocations : List ToolInvocation) (resolve : ToolResolver) :
    Option (List PinnedInvocation) :=
  invocations.mapM fun pin => do
    let bytes ← resolve pin
    pure ⟨pin, ← Digest.sha .tool bytes⟩

theorem pinsOf_spec {invocations : List ToolInvocation} {resolve : ToolResolver}
    {pins : List PinnedInvocation} (resolved : pinsOf invocations resolve = some pins) :
    pins.map (·.invocation) = invocations ∧
      ∀ pin ∈ pins, ∃ bytes, resolve pin.invocation = some bytes ∧
        Digest.sha .tool bytes = some pin.binary := by
  induction invocations generalizing pins with
  | nil => cases resolved; exact ⟨rfl, fun _ h => by cases h⟩
  | cons head rest ih =>
    simp only [pinsOf, List.mapM_cons, bind, Option.bind_eq_some_iff, pure,
      Option.some.injEq] at resolved
    obtain ⟨pin, ⟨bytes, hbytes, digest, hdigest, rfl⟩, tail, htail, rfl⟩ := resolved
    obtain ⟨map, all⟩ := ih htail
    refine ⟨by rw [List.map_cons, map], fun p member => ?_⟩
    rcases List.mem_cons.mp member with rfl | member
    · exact ⟨bytes, hbytes, hdigest⟩
    · exact all p member

/-- **The recorded pins pass `ToolPinsMatch` with the resolver they were read from**: a certificate
recording the pins `pinsOf` reads at a profile listing exactly their invocations passes
`ToolPinsMatch` in every replay context with that resolver. `concrete build` reads them with its
accepted trace's resolver (`Trace.resolve`), the resolver of the native handoff
(`Native.lcb_handoffs`, `Native.llvm_handoffs`). -/
theorem pinsOf_toolPinsMatch {invocations : List ToolInvocation} {resolve : ToolResolver}
    {pins : List PinnedInvocation} (resolved : pinsOf invocations resolve = some pins)
    {c : PreLinkCertificate} (tools : c.tools = pins) (listed : c.profile.tools = invocations)
    {ctx : ReplayContext} (resolver : ctx.resolve = resolve) : ToolPinsMatch ctx c := by
  obtain ⟨map, all⟩ := pinsOf_spec resolved
  subst tools resolver
  exact ⟨map.trans listed.symm, all⟩

/-- The production profile of a selection's target, SSA work limit and image stack budget with the plan's tool
invocations (`Plan.profile` of `Driver.productionProfile`). -/
def profile (s : Driver.Selection) (plan : Plan) : ImageTheorem.Profile :=
  ⟨s.target, Driver.productionBIRSlots, s.imageStack, s.ssaWork, plan.pins⟩

/-! ## LCB -/

/-- The native digests of an LCB build: its body and runtime objects, its link inputs in order and
its image. -/
def lcbNative (b : Premises.RegistryLCBBuild) : Option Replay.NativeDigests := do
  pure ⟨← Digest.sha .objectFile b.bodyObject, ← Digest.sha .objectFile b.runtimeObject,
    ← b.linkInputs.mapM (Digest.sha .linkInput), ← Digest.sha .executable b.image⟩

/-- **The native digests are the build's**: a verifier holding the digests `lcbNative` computes of
a build, and the build's body and runtime assembly, read that build (`Replay.ReadsBuild`), and its
link-input digests are those of the build's link inputs. -/
theorem lcbNative_reads {b : Premises.RegistryLCBBuild} {n : Replay.NativeDigests}
    (computed : lcbNative b = some n) {i : Replay.BuildInputs} (native : i.native = n)
    (body : i.bodyAssemblyFile = b.bodyAssembly) (runtime : i.runtimeAssemblyFile = b.runtimeAssembly) :
    Replay.ReadsBuild i b b.image ∧ b.linkInputs.mapM (Digest.sha .linkInput) = some n.linkInputs := by
  simp only [lcbNative, bind, Option.bind_eq_some_iff, pure, Option.some.injEq] at computed
  obtain ⟨body', hbody, runtime', hruntime, links, hlinks, exe, hexe, rfl⟩ := computed
  unfold Replay.ReadsBuild
  rw [native]
  exact ⟨⟨body.symm, runtime.symm, hbody, hruntime, hexe⟩, hlinks⟩

/-- The published LCB carrier a receipt records only by digest: the runtime input `lcb_rt.ssa`
has the recorded runtime-input digest. (`Replay.check` hashes `lcb_body.s` and `lcb_rt.s` and
recomputes the runtime input from the run; this binds the published file to that digest.) -/
def lcbCarriers (r : Receipt) (runtimeInput : List UInt8) : Bool :=
  match r.certificate.inputs with
  | .lcb l => decide (Digest.shaList .runtimeInput runtimeInput = some l.runtimeInput)
  | .llvm _ => false

/-- The run's inputs of an LCB build: the selection's slice, route, target, source and manifest
bytes, the traced `lcb_rt.s`, the environment and the native digests. -/
def lcbRun (env : Replay.Environment) (s : Driver.Selection) (b : Premises.RegistryLCBBuild)
    (native : Replay.NativeDigests) : Replay.RunInputs :=
  ⟨ConcreteSpec.StageInterface.slice0, s.route, s.target, s.input, s.manifestBytes, b.runtimeAssembly,
    env, native⟩

/-- **The LCB receipt of a build**: the producer's publication (`Produce.lcbPublish`) of the
selection's run at its production profile with the trace's pins and native digests, provided the
body it assembles is the published `lcb_body.s` the trace's body assembler read and the published
`lcb_rt.ssa` (the plan's root) has the recorded digest. -/
def lcbReceipt (env : Replay.Environment) (s : Driver.Selection) (plan : Plan) (t : Trace) :
    Except String Receipt :=
  match lcbNative t.lcbBuild, pinsOf plan.pins t.resolve with
  | none, _ => .error "an LCB native output is outside SHA-256's domain"
  | _, none => .error "an LCB tool pin does not resolve to the executable its job ran"
  | some native, some tools =>
    match Produce.lcbPublish registry (claim .lcb s.route) (profile s plan) tools
        (lcbRun env s t.lcbBuild native) with
    | none => .error "the receipt producer refused the LCB build (Produce.lcbPublish)"
    | some (body, r) =>
      if body.data.toList ≠ t.lcbBuild.bodyAssembly.data.toList then
        .error "the published lcb_body.s is not the receipt's assembly of the run"
      else match lookupPath "lcb_rt.ssa" plan.roots with
        | none => .error "the LCB plan has no lcb_rt.ssa root"
        | some runtime =>
          if lcbCarriers r runtime.data.toList = false then
            .error "the published lcb_rt.ssa does not have the receipt's runtime-input digest"
          else .ok r

/-- **What a published LCB receipt records**: the native digests of the traced build, the tool pins
the trace resolves, and the producer's publication (`Produce.lcbPublish`) of the selection's run with
them, whose body is the traced body assembly. -/
theorem lcbReceipt_spec {env : Replay.Environment} {s : Driver.Selection} {plan : Plan} {t : Trace}
    {r : Receipt} (published : lcbReceipt env s plan t = .ok r) :
    ∃ native tools, lcbNative t.lcbBuild = some native ∧ pinsOf plan.pins t.resolve = some tools ∧
      Produce.lcbPublish registry (claim .lcb s.route) (profile s plan) tools
        (lcbRun env s t.lcbBuild native) = some (t.lcbBuild.bodyAssembly, r) := by
  unfold lcbReceipt at published
  cases hnative : lcbNative t.lcbBuild with
  | none => rw [hnative] at published; cases published
  | some native =>
    cases hpins : pinsOf plan.pins t.resolve with
    | none => rw [hnative, hpins] at published; cases published
    | some tools =>
      rw [hnative, hpins] at published
      dsimp only at published
      cases produced : Produce.lcbPublish registry (claim .lcb s.route) (profile s plan) tools
          (lcbRun env s t.lcbBuild native) with
      | none => rw [produced] at published; cases published
      | some pair =>
        obtain ⟨body, r'⟩ := pair
        rw [produced] at published
        dsimp only at published
        by_cases same : body.data.toList = t.lcbBuild.bodyAssembly.data.toList
        · simp only [same, ne_eq, not_true_eq_false, ↓reduceIte] at published
          split at published
          · cases published
          · split at published
            · cases published
            · cases published
              have body_eq : body = t.lcbBuild.bodyAssembly := ByteArray.ext (Array.toList_inj.mp same)
              exact ⟨native, tools, rfl, rfl, body_eq ▸ produced⟩
        · simp only [same, ne_eq, not_false_eq_true, ↓reduceIte] at published; cases published

/-- **A published LCB receipt passes the LCB replay term** on the run's inputs, the published body
and its own file. -/
theorem lcbReceipt_check {env : Replay.Environment} {s : Driver.Selection} {plan : Plan} {t : Trace}
    {r : Receipt} (published : lcbReceipt env s plan t = .ok r) :
    ∃ native, lcbNative t.lcbBuild = some native ∧
      Replay.check registry
        ⟨⟨lcbRun env s t.lcbBuild native, t.lcbBuild.bodyAssembly⟩, Records.receiptFile.encode r⟩ = true :=
  have ⟨native, _, computed, _, produced⟩ := lcbReceipt_spec published
  ⟨native, computed, Produce.lcbPublish_check produced⟩

/-! ## LLVM -/

/-- The native digests of an LLVM build: its component and launcher objects, its link inputs in
order and its image. -/
def llvmNative (b : Premises.RegistryLLVMBuild) : Option Replay.LLVMNativeDigests := do
  pure ⟨← Digest.sha .objectFile b.componentObject, ← Digest.sha .objectFile b.launcherObject,
    ← b.linkInputs.mapM (Digest.sha .linkInput), ← Digest.sha .executable b.image⟩

/-- **The native digests are the build's** (`Replay.ReadsLLVMBuild`). -/
theorem llvmNative_reads {b : Premises.RegistryLLVMBuild} {n : Replay.LLVMNativeDigests}
    (computed : llvmNative b = some n) {i : Replay.LLVMBuildInputs} (native : i.native = n) :
    Replay.ReadsLLVMBuild i b b.image := by
  simp only [llvmNative, bind, Option.bind_eq_some_iff, pure, Option.some.injEq] at computed
  obtain ⟨component, hcomponent, launcher, hlauncher, links, hlinks, exe, hexe, rfl⟩ := computed
  unfold Replay.ReadsLLVMBuild
  rw [native]
  exact ⟨hcomponent, hlauncher, hlinks, hexe⟩

/-- The published LLVM carriers: `component.ll` and `launcher.ll` have the recorded module digests,
which the LLVM replay term recomputes from the run (`Replay.LLVMInputsAt`). -/
def llvmCarriers (r : Receipt) (component launcher : List UInt8) : Bool :=
  match r.certificate.inputs with
  | .llvm l => decide (Digest.shaList .llvmModule component = some l.componentModule) &&
      decide (Digest.shaList .llvmModule launcher = some l.launcherModule)
  | .lcb _ => false

/-- The build's inputs of an LLVM build. -/
def llvmRun (env : Replay.Environment) (s : Driver.Selection) (native : Replay.LLVMNativeDigests) :
    Replay.LLVMBuildInputs :=
  ⟨ConcreteSpec.StageInterface.slice0, s.route, s.target, s.input, s.manifestBytes, env, native⟩

/-- **The LLVM receipt of a build**: the producer's receipt (`Produce.llvmReceipt`) of the
selection's run at its production profile with the trace's pins and native digests, provided the
published `component.ll` and `launcher.ll` (the plan's roots) have the recorded module digests. -/
def llvmReceipt (env : Replay.Environment) (s : Driver.Selection) (plan : Plan) (t : Trace) :
    Except String Receipt :=
  match llvmNative t.llvmBuild, pinsOf plan.pins t.resolve with
  | none, _ => .error "an LLVM native output is outside SHA-256's domain"
  | _, none => .error "an LLVM tool pin does not resolve to the executable its job ran"
  | some native, some tools =>
    match Produce.llvmReceipt registry (claim .llvm s.route) (profile s plan) tools
        (llvmRun env s native) with
    | none => .error "the receipt producer refused the LLVM build (Produce.llvmReceipt)"
    | some r =>
      match lookupPath "component.ll" plan.roots, lookupPath "launcher.ll" plan.roots with
      | some component, some launcher =>
        if llvmCarriers r component.data.toList launcher.data.toList = false then
          .error "a published LLVM module does not have the receipt's module digest"
        else .ok r
      | _, _ => .error "the LLVM plan has no component.ll or launcher.ll root"

/-- **A published LLVM receipt passes the LLVM replay term** on the build's inputs and its own file. -/
theorem llvmReceipt_check {env : Replay.Environment} {s : Driver.Selection} {plan : Plan} {t : Trace}
    {r : Receipt} (published : llvmReceipt env s plan t = .ok r) :
    ∃ native, llvmNative t.llvmBuild = some native ∧
      Replay.checkLLVM registry ⟨llvmRun env s native, Records.receiptFile.encode r⟩ = true := by
  unfold llvmReceipt at published
  cases hnative : llvmNative t.llvmBuild with
  | none => rw [hnative] at published; cases published
  | some native =>
    cases hpins : pinsOf plan.pins t.resolve with
    | none => rw [hnative, hpins] at published; cases published
    | some tools =>
      rw [hnative, hpins] at published
      dsimp only at published
      cases produced : Produce.llvmReceipt registry (claim .llvm s.route) (profile s plan) tools
          (llvmRun env s native) with
      | none => rw [produced] at published; cases published
      | some r' =>
        rw [produced] at published
        dsimp only at published
        split at published
        · split at published
          · cases published
          · cases published
            exact ⟨native, rfl, Produce.llvmReceipt_check produced⟩
        · cases published

/-! ## The published files -/

/-- The receipt of one backend's accepted build (`lcbReceipt`, `llvmReceipt`). -/
def ofBackend (env : Replay.Environment) (s : Driver.Selection) (backend : String) (plan : Plan)
    (t : Trace) : Except String Receipt :=
  match backend with
  | "lcb" => lcbReceipt env s plan t
  | "llvm" => llvmReceipt env s plan t
  | _ => throw s!"no receipt producer for backend {backend}"

/-- The receipt and certificate files of a receipt, named `<backend>.receipt` and
`<backend>.certificate`. -/
def filesOf (backend : String) (r : Receipt) : List (FilePath × ByteArray) :=
  [(FilePath.mk s!"{backend}.receipt", ⟨(Records.receiptFile.encode r).toArray⟩),
    (FilePath.mk s!"{backend}.certificate", ⟨(Records.certificateFile.encode r.certificate).toArray⟩)]

/-- The receipt and certificate files of one backend's accepted build. -/
def files (env : Replay.Environment) (s : Driver.Selection) (backend : String) (plan : Plan)
    (t : Trace) : Except String (List (FilePath × ByteArray)) :=
  filesOf backend <$> ofBackend env s backend plan t

end Concrete.Native.Receipt
