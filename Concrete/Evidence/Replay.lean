import Concrete.Certificate

/-!
# Kernel replay of an LCB receipt (R-0743 step 7d.4)

`Replay.check registry inputs` is the closed Boolean term `concrete verify` asks the kernel to
evaluate (the design, and what stays outside the term, is in `Concrete.Evidence.Codecs`, "Kernel
replay"). It decodes the receipt file, selects the recorded claim's instance, reruns it on the
source, assembles the body in process and checks every digest it can recompute.

`Replay.sound` states what a passing check establishes: the decoded receipt, its selection and
the run's carriers, with `PreLinkEnvelope`, `InstanceRunAt`, `ProjectMatches`, the selection's
claim, the format, executable and certificate digests of `ReceiptEnvelope`, and the ordered link
input digests, against any replay context whose compiler and specification digests are the
inputs (`IdentityOf`) and any native build whose published files the verifier read (`ReadsBuild`,
with the build's pinned revision and compiler identity, `RevisionOf`). Those hypotheses are the
replay environment's: the verifier's file reads and compiled hashing (`P_lean_runtime`,
`P_lean_compiler`), the identity of the library the kernel runs in, and the native build's
record. The conjuncts of `RegistryReceiptChecks` not concluded here (the replay commands and
execution-trust list, `ReceiptGraphChecks`, `PreLinkToolsMatch`, `NoteMatches`) and the LLVM and
refusal counterparts are the obligations listed there.
-/

namespace Concrete.Evidence.Replay

open Concrete.Certificate Concrete.ImageTheorem
open Concrete.Evidence.Wire.Canonical (payload)

/-- The digests of the files only the native tools produce, computed outside the term by the
verifier's compiled `Digest.sha` over the published files (`lcb_rt.s`, `lcb_body.o`, `lcb_rt.o`,
the pinned link inputs in link order, the executable). -/
structure NativeDigests where
  runtimeAssembly : Digest .assembly
  bodyObject : Digest .objectFile
  runtimeObject : Digest .objectFile
  linkInputs : List (Digest .linkInput)
  executable : Digest .executable

/-- What the verifier hands the checked term: the receipt file's bytes, the loaded source, the
root manifest's bytes (`none` in single-file mode), the published `lcb_body.s`, the compiler and
specification digests of the verifying library, and the native file digests. -/
structure Inputs where
  receipt : List UInt8
  input : Stages.Input
  manifest : Option ByteArray
  bodyAssemblyFile : ByteArray
  compiler : Digest .compiler
  spec : Digest .spec
  native : NativeDigests

/-- The LCB inputs a certificate records are those the kernel recomputes from the run's `output`
and its body `assembly`, and the native digests the verifier computed. -/
def LCBInputsAt (native : NativeDigests) {profile : Interfaces.Profile} (output : Interfaces.LCBInput profile)
    (assembly : String) : BackendInputs → Prop
  | .lcb l =>
    pinnedLCBRevision = some l.revision ∧
    l.compilerIdentity = LeanCompilerBackend.Verified.compilerBuildIdentity ∧
    Digest.sha .lcbFunction (payload output.body) = some l.function ∧
    Digest.sha .lcbJob (payload (Backend.LCBJob.lcbFunctionJob output.body)) = some l.job ∧
    Digest.sha .siteTable (payload output.sites) = some l.siteTable ∧
    Digest.sha .runtimeInput output.runtimeInput = some l.runtimeInput ∧
    Digest.sha .assembly assembly.toUTF8 = some l.bodyAssembly ∧
    l.runtimeAssembly = native.runtimeAssembly ∧
    l.bodyObject = native.bodyObject ∧ l.runtimeObject = native.runtimeObject
  | .llvm _ => False

instance (native : NativeDigests) {profile : Interfaces.Profile} (output : Interfaces.LCBInput profile)
    (assembly : String) (inputs : BackendInputs) : Decidable (LCBInputsAt native output assembly inputs) :=
  match inputs with
  | .lcb _ => inferInstanceAs (Decidable (_ ∧ _))
  | .llvm _ => inferInstanceAs (Decidable False)

/-- What the term checks of a decoded receipt `r` against the run's BIR carrier `bir`, its output
`output` and the output's body `assembly`. -/
def Checks (i : Inputs) (r : Receipt) {slice : ConcreteSpec.StageInterface.Slice}
    {profile : Interfaces.Profile} (bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice) profile)
    (output : Interfaces.LCBInput profile) (assembly : String) : Prop :=
  r.certificate.claim.format = Evidence.Records.format ∧
  r.executable = i.native.executable ∧
  Digest.sha .preLinkCertificate (payload r.certificate) = some r.certificateDigest ∧
  Digest.sha .source i.input.source = some r.certificate.identity.source ∧
  r.certificate.identity.sourcePath = i.input.path ∧
  r.certificate.identity.compiler = i.compiler ∧ r.certificate.identity.spec = i.spec ∧
  ProjectMatches i.manifest r.certificate.identity.manifest r.certificate.identity.languageRules
    r.certificate.profile.maxSSAWork ∧
  r.certificate.loweringPath = lcbPath r.certificate.profile.target ∧
  Digest.sha .bir (payload bir) = some r.certificate.bir ∧
  LCBInputsAt i.native output assembly r.certificate.inputs ∧
  r.certificate.orderedLinkInputs = i.native.linkInputs ∧
  i.bodyAssemblyFile = assembly.toUTF8

instance Checks.decidable (i : Inputs) (r : Receipt) {slice : ConcreteSpec.StageInterface.Slice}
    {profile : Interfaces.Profile} (bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice) profile)
    (output : Interfaces.LCBInput profile) (assembly : String) : Decidable (Checks i r bir output assembly) :=
  inferInstanceAs (Decidable (_ ∧ _))

/-- The instance key a receipt's claim selects on the LCB backend. -/
def lcbKey (r : Receipt) : Driver.InstanceKey :=
  ⟨r.certificate.claim.key.slice, .lcb, r.certificate.claim.key.route⟩

/-- **The checked term.** Decode the receipt file within the limit, select the recorded claim's
instance at the LCB profile the recorded profile selects, rerun it on the source, assemble the
body and check (`Checks`). -/
def check (registry : ClaimRegistry) (i : Inputs) : Bool :=
  match Records.receiptFile.readWithin Codecs.receiptLimit i.receipt with
  | none => false
  | some r =>
    match Driver.selectClaim registry (lcbKey r)
        ⟨Premises.RegistryLCBProfile r.certificate.profile, rfl⟩ r.certificate.claim with
    | .error _ => false
    | .ok sel =>
      match Driver.carriersFor sel.inst sel.profile (i.input.stageSourceFor (lcbKey r).slice) with
      | .error _ => false
      | .ok c =>
        match Backend.EmitLCB.assemble c.output with
        | .error _ => false
        | .ok assembly => @decide _ (Checks.decidable i r c.bir c.output assembly)

/-- A passing check decodes a receipt, selects its claim, runs the instance and assembles the
body, and the checks hold of exactly those. -/
theorem check_sound {registry : ClaimRegistry} {i : Inputs} (passed : check registry i = true) :
    ∃ r, Records.receiptFile.readWithin Codecs.receiptLimit i.receipt = some r ∧
    ∃ sel, Driver.selectClaim registry (lcbKey r)
        ⟨Premises.RegistryLCBProfile r.certificate.profile, rfl⟩ r.certificate.claim = .ok sel ∧
    ∃ bir output assembly, InstanceRunAt sel.inst sel.profile i.input bir output ∧
      Backend.EmitLCB.assemble output = .ok assembly ∧ Checks i r bir output assembly := by
  unfold check at passed
  split at passed
  · cases passed
  · rename_i r decoded
    split at passed
    · cases passed
    · rename_i sel selected
      split at passed
      · cases passed
      · rename_i c ran
        split at passed
        · cases passed
        · rename_i assembly assembled
          exact ⟨r, decoded, sel, selected, c.bir, c.output, assembly, ⟨c, ran, rfl, rfl⟩, assembled,
            @of_decide_eq_true _ (Checks.decidable i r c.bir c.output assembly) passed⟩

/-- The replay context's compiler and specification digests are the term's inputs: the identity
of the library the kernel checks in (a premise of the replay environment). -/
def IdentityOf (ctx : ReplayContext) (i : Inputs) : Prop :=
  Digest.sha .compiler ctx.compiler = some i.compiler ∧ Digest.sha .spec ctx.spec = some i.spec

/-- The verifier read the published build: the `lcb_body.s` bytes it handed the term are the
build's body assembly, and the native digests are `Digest.sha` of the build's runtime assembly,
objects and link inputs and of the published executable `exe` (`P_lean_runtime`,
`P_lean_compiler`). -/
def ReadsBuild (i : Inputs) (build : Premises.RegistryLCBBuild) (exe : ByteArray) : Prop :=
  build.bodyAssembly = i.bodyAssemblyFile ∧
  Digest.sha .assembly build.runtimeAssembly = some i.native.runtimeAssembly ∧
  Digest.sha .objectFile build.bodyObject = some i.native.bodyObject ∧
  Digest.sha .objectFile build.runtimeObject = some i.native.runtimeObject ∧
  build.linkInputs.mapM (Digest.sha .linkInput) = some i.native.linkInputs ∧
  Digest.sha .executable exe = some i.native.executable

/-- The build's pinned backend revision and compiler identity (the first two conjuncts of the
native handoff, `Premises.RegistryLCBHandoffs`). -/
def RevisionOf (build : Premises.RegistryLCBBuild) : Prop :=
  pinnedLCBRevision = some build.revision ∧
  build.compilerIdentity = LeanCompilerBackend.Verified.compilerBuildIdentity

/-- **The checks give the certificate's envelope** at every replay context with the inputs'
identity and every native build the verifier read. -/
theorem Checks.envelope {i : Inputs} {r : Receipt} {slice : ConcreteSpec.StageInterface.Slice}
    {profile : Interfaces.Profile} {bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice) profile}
    {output : Interfaces.LCBInput profile} {assembly : String}
    (checks : Checks i r bir output assembly) {ctx : ReplayContext} (identity : IdentityOf ctx i)
    {build : Premises.RegistryLCBBuild} {exe : ByteArray} (reads : ReadsBuild i build exe)
    (revision : RevisionOf build) :
    PreLinkEnvelope ctx i.input r.certificate bir output build ∧
    r.certificate.claim.format = Evidence.Records.format ∧
    Digest.sha .executable exe = some r.executable ∧
    Digest.sha .preLinkCertificate (payload r.certificate) = some r.certificateDigest ∧
    build.linkInputs.mapM (Digest.sha .linkInput) = some r.certificate.orderedLinkInputs ∧
    ProjectMatches i.manifest r.certificate.identity.manifest r.certificate.identity.languageRules
      r.certificate.profile.maxSSAWork := by
  obtain ⟨format, executable, certificate, source, path, compiler, spec, project, lowering, birDigest,
    inputs, links, body⟩ := checks
  obtain ⟨bodyFile, runtimeAssembly, bodyObject, runtimeObject, linkInputs, exeDigest⟩ := reads
  refine ⟨⟨format, ⟨source, path, compiler ▸ identity.1, spec ▸ identity.2⟩, lowering, birDigest, ?_⟩,
    format, executable ▸ exeDigest, certificate, links ▸ linkInputs, project⟩
  unfold RegistryInputsMatch
  revert inputs
  cases r.certificate.inputs with
  | llvm _ => intro inputs; exact inputs.elim
  | lcb l =>
    rintro ⟨rev, compilerIdentity, function, job, sites, runtime, bodyDigest, runtimeAsm, bodyObj,
      runtimeObj⟩
    refine ⟨Option.some.inj (rev.symm.trans revision.1), compilerIdentity.trans revision.2.symm,
      function, job, sites, runtime, ?_, runtimeAsm ▸ runtimeAssembly, bodyObj ▸ bodyObject,
      runtimeObj ▸ runtimeObject⟩
    rw [bodyFile, body]
    exact bodyDigest

/-- **Replay soundness.** A passing check decodes the receipt file to a receipt within the limit
whose recorded claim selects an instance (`Driver.selectClaim`); that instance's run at the
recorded profile gives the only carriers it can bind (`InstanceRunAt`); and, at every replay
context with the inputs' identity and every native build the verifier read with its pinned
revision, the receipt passes the certificate's envelope, the receipt envelope's format,
executable and certificate digests, the ordered link inputs, the project binding and the
selection's claim. -/
theorem sound {registry : ClaimRegistry} {i : Inputs} (passed : check registry i = true) :
    ∃ r, Records.receiptFile.readWithin Codecs.receiptLimit i.receipt = some r ∧
    ∃ sel, Driver.selectClaim registry (lcbKey r)
        ⟨Premises.RegistryLCBProfile r.certificate.profile, rfl⟩ r.certificate.claim = .ok sel ∧
    ∃ bir output, InstanceRunAt sel.inst sel.profile i.input bir output ∧
      r.certificate.claim = sel.claim ∧
      ∀ (ctx : ReplayContext), IdentityOf ctx i →
      ∀ (build : Premises.RegistryLCBBuild) (exe : ByteArray), ReadsBuild i build exe → RevisionOf build →
        PreLinkEnvelope ctx i.input r.certificate bir output build ∧
        r.certificate.claim.format = Evidence.Records.format ∧
        Digest.sha .executable exe = some r.executable ∧
        Digest.sha .preLinkCertificate (payload r.certificate) = some r.certificateDigest ∧
        build.linkInputs.mapM (Digest.sha .linkInput) = some r.certificate.orderedLinkInputs ∧
        ProjectMatches i.manifest r.certificate.identity.manifest r.certificate.identity.languageRules
          r.certificate.profile.maxSSAWork := by
  obtain ⟨r, decoded, sel, selected, bir, output, assembly, ran, _, checks⟩ := check_sound passed
  exact ⟨r, decoded, sel, selected, bir, output, ran, (Driver.selectClaim_ok selected).2.2.1.symm,
    fun _ identity _ _ reads revision => checks.envelope identity reads revision⟩

end Concrete.Evidence.Replay
