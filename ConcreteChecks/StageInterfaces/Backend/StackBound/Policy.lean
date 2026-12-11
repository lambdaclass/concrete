import ConcreteSpec.CoreEquations
import Concrete.Driver.Build
import ConcreteChecks.StageInterfaces.Backend.StackBound.BodyFrame

/-!
# Interim Coordinator Ruling controls for `[policy] max-stack-bytes`

Control 5 of `ConcreteChecks.StageInterfaces.Backend.StackBound`: the 2026-12-09 interim
Coordinator Ruling. `[policy] max-stack-bytes` of `1`, `31`, `32` and `8388608` resolves through
`Driver.Project.resolve` and `Driver.imageStackBytesOf`; `Driver.productionProfile` keeps
`maxImageStackBytes` at `Driver.productionImageStackBytes` (8 MiB) on both backends;
`Driver.build` succeeds on both for `fn main() -> u8 { return 20 + 22; }`; and both backends'
stack facts report `notEstablished` at each of those four budgets.
-/

namespace ConcreteChecks.StageInterfaces.Backend.StackBound

open Concrete Concrete.Interfaces
open Concrete.Backend.StackBound
open ConcreteSpec.Core ConcreteSpec.Project
open ConcreteSpec.StageInterface
open LeanCompilerBackend.Verified

/-- Extract `Driver.build` success directly from `Driver.KernelEval.runSparse`. -/
private theorem driverBuild_ok_of_sparse (backend : BackendKind) (target : Concrete.Backend.LCB.Target)
    (ssaWork : Nat) (src : Source)
    (h : ((Driver.KernelEval.runSparse
        (Driver.production (Driver.productionProfile backend target ssaWork)) .checked src).bind
          Except.toOption).isSome = true) :
    Driver.build backend target ssaWork src =
      .ok (((Driver.KernelEval.runSparse
        (Driver.production (Driver.productionProfile backend target ssaWork)) .checked src).bind
          Except.toOption).get h) := by
  revert h
  cases hSp : Driver.KernelEval.runSparse
      (Driver.production (Driver.productionProfile backend target ssaWork)) .checked src with
  | none => intro h; cases h
  | some res =>
    cases res with
    | error _ => intro h; cases h
    | ok out =>
      intro _
      rw [Driver.build_eq_run, Driver.KernelEval.run_of_sparse hSp]
      rfl

private def manifest1 : ByteArray :=
  "language-rules-version = \"0.1\"\n[policy]\nmax-stack-bytes = 1\n".toUTF8

private def manifest31 : ByteArray :=
  "language-rules-version = \"0.1\"\n[policy]\nmax-stack-bytes = 31\n".toUTF8

private def manifest32 : ByteArray :=
  "language-rules-version = \"0.1\"\n[policy]\nmax-stack-bytes = 32\n".toUTF8

private def manifest8M : ByteArray :=
  "language-rules-version = \"0.1\"\n[policy]\nmax-stack-bytes = 8388608\n".toUTF8

set_option maxRecDepth 8192 in
private theorem prodLCBSparse_ok :
    ((Driver.KernelEval.runSparse
        (Driver.production (Driver.productionProfile .lcb .aarch64Macos Driver.productionSSAWork))
        .checked Slice0EndToEnd.source).bind Except.toOption).isSome = true := by
  decide +kernel

set_option maxRecDepth 8192 in
private theorem prodLLVMSparse_ok :
    ((Driver.KernelEval.runSparse
        (Driver.production (Driver.productionProfile .llvm .aarch64Macos Driver.productionSSAWork))
        .checked Slice0EndToEnd.source).bind Except.toOption).isSome = true := by
  decide +kernel

/-- Both `Driver.build .lcb` and `Driver.build .llvm` succeed on `fn main() -> u8 { return 20 + 22; }`
at the fixed 8 MiB OS-provisioning profile (`Driver.productionImageStackBytes`), never refusing
or accepting on the basis of LCB's internal 32-byte `planFrame` body-frame size alone. -/
theorem b2_both_backends_build_and_keep_8mib_profile :
    (Driver.productionProfile .lcb .aarch64Macos Driver.productionSSAWork).maxImageStackBytes =
      Driver.productionImageStackBytes ∧
    (Driver.productionProfile .llvm .aarch64Macos Driver.productionSSAWork).maxImageStackBytes =
      Driver.productionImageStackBytes ∧
    Driver.productionImageStackBytes = 8 * 1024 * 1024 ∧
    (Driver.build .lcb .aarch64Macos Driver.productionSSAWork Slice0EndToEnd.source).isOk = true ∧
    (Driver.build .llvm .aarch64Macos Driver.productionSSAWork Slice0EndToEnd.source).isOk = true := by
  have hLcb := driverBuild_ok_of_sparse .lcb .aarch64Macos Driver.productionSSAWork
    Slice0EndToEnd.source prodLCBSparse_ok
  have hLlvm := driverBuild_ok_of_sparse .llvm .aarch64Macos Driver.productionSSAWork
    Slice0EndToEnd.source prodLLVMSparse_ok
  refine ⟨rfl, rfl, rfl, ?_, ?_⟩
  · rw [hLcb]; rfl
  · rw [hLlvm]; rfl

private theorem lcbStackFact_notEstablished_of_frameBytes {profile : Profile}
    {output : LCBInput profile} {bodyFrame budget : Nat}
    (hFrame : (planFrame output.body).frameBytes = bodyFrame) :
    (Driver.lcbStackFact output budget).status = "notEstablished" ∧
    (Driver.lcbStackFact output budget).imageBoundBytes = none ∧
    (Driver.lcbStackFact output budget).internalBodyFrameBytes = some bodyFrame ∧
    (Driver.lcbStackFact output budget).budgetBytes = budget ∧
    (Driver.lcbStackFact output budget).policyStatus = "notEstablished" ∧
    (Driver.lcbStackFact output budget).accepted = false ∧
    (Driver.lcbStackFact output budget).rule = clauseRule := by
  unfold Driver.lcbStackFact
  simp [lcbBodyFrameBytes, hFrame, stackPolicyRule]

private theorem llvmStackFact_notEstablished (budget : Nat) :
    (Driver.llvmStackFact budget).status = "notEstablished" ∧
    (Driver.llvmStackFact budget).imageBoundBytes = none ∧
    (Driver.llvmStackFact budget).internalBodyFrameBytes = none ∧
    (Driver.llvmStackFact budget).budgetBytes = budget ∧
    (Driver.llvmStackFact budget).policyStatus = "notEstablished" ∧
    (Driver.llvmStackFact budget).accepted = false ∧
    (Driver.llvmStackFact budget).rule = clauseRule := by
  unfold Driver.llvmStackFact
  simp [stackPolicyRule]

/-- End-to-end B2 control: `[policy] max-stack-bytes` (`1`, `31`, `32`, `8388608`) resolves via
`Driver.Project.resolve` / `Driver.imageStackBytesOf`; BOTH `Driver.lcbStackFact` and
`Driver.llvmStackFact` report `status = "notEstablished"`, `imageBoundBytes = none`,
`policyStatus = "notEstablished"`, `accepted = false`, and `rule = clauseRule` across all four
budgets (never accepting or refusing on LCB's 32-byte `internalBodyFrameBytes` alone); and
`Concrete.Premises.stackBudgetStatus` is published in `Concrete.Premises.trustedBaseLines`. -/
theorem b2_manifest_and_notEstablished_facts :
    (match Driver.Project.resolve (some manifest1) with
     | .ok r => Driver.imageStackBytesOf r.settings = 1
     | .error _ => False) ∧
    (match Driver.Project.resolve (some manifest31) with
     | .ok r => Driver.imageStackBytesOf r.settings = 31
     | .error _ => False) ∧
    (match Driver.Project.resolve (some manifest32) with
     | .ok r => Driver.imageStackBytesOf r.settings = 32
     | .error _ => False) ∧
    (match Driver.Project.resolve (some manifest8M) with
     | .ok r => Driver.imageStackBytesOf r.settings = 8388608
     | .error _ => False) ∧
    (∀ budget ∈ [1, 31, 32, 8388608],
      let fLcb := Driver.lcbStackFact (Slice0EndToEnd.output .checked) budget
      let fLlvm := Driver.llvmStackFact budget
      fLcb.status = "notEstablished" ∧ fLcb.imageBoundBytes = none ∧
      fLcb.internalBodyFrameBytes = some 32 ∧ fLcb.policyStatus = "notEstablished" ∧
      fLcb.accepted = false ∧ fLcb.rule = clauseRule ∧
      fLlvm.status = "notEstablished" ∧ fLlvm.imageBoundBytes = none ∧
      fLlvm.internalBodyFrameBytes = none ∧ fLlvm.policyStatus = "notEstablished" ∧
      fLlvm.accepted = false ∧ fLlvm.rule = clauseRule) ∧
    Concrete.Premises.stackBudgetStatus ∈ Concrete.Premises.trustedBaseLines := by
  have hDec1 : Driver.Project.decodeManifest manifest1 =
      .ok (⟨0, 1⟩, ⟨some ⟨⟨0, 1⟩, ⟨25, 30⟩⟩, none, some 1⟩) := by cbv
  have hHash1 : (Driver.Project.ManifestIdentity.of? (some manifest1)).isSome = true := by
    decide +kernel
  have hDec31 : Driver.Project.decodeManifest manifest31 =
      .ok (⟨0, 1⟩, ⟨some ⟨⟨0, 1⟩, ⟨25, 30⟩⟩, none, some 31⟩) := by cbv
  have hHash31 : (Driver.Project.ManifestIdentity.of? (some manifest31)).isSome = true := by
    decide +kernel
  have hDec32 : Driver.Project.decodeManifest manifest32 =
      .ok (⟨0, 1⟩, ⟨some ⟨⟨0, 1⟩, ⟨25, 30⟩⟩, none, some 32⟩) := by cbv
  have hHash32 : (Driver.Project.ManifestIdentity.of? (some manifest32)).isSome = true := by
    decide +kernel
  have hDec8M : Driver.Project.decodeManifest manifest8M =
      .ok (⟨0, 1⟩, ⟨some ⟨⟨0, 1⟩, ⟨25, 30⟩⟩, none, some 8388608⟩) := by cbv
  have hHash8M : (Driver.Project.ManifestIdentity.of? (some manifest8M)).isSome = true := by
    decide +kernel
  have hRes1 : (match Driver.Project.resolve (some manifest1) with
      | .ok r => Driver.imageStackBytesOf r.settings = 1 | .error _ => False) := by
    obtain ⟨id1, hId1⟩ := Option.isSome_iff_exists.mp hHash1
    rw [Driver.Project.resolve_ok hDec1 hId1]; rfl
  have hRes31 : (match Driver.Project.resolve (some manifest31) with
      | .ok r => Driver.imageStackBytesOf r.settings = 31 | .error _ => False) := by
    obtain ⟨id31, hId31⟩ := Option.isSome_iff_exists.mp hHash31
    rw [Driver.Project.resolve_ok hDec31 hId31]; rfl
  have hRes32 : (match Driver.Project.resolve (some manifest32) with
      | .ok r => Driver.imageStackBytesOf r.settings = 32 | .error _ => False) := by
    obtain ⟨id32, hId32⟩ := Option.isSome_iff_exists.mp hHash32
    rw [Driver.Project.resolve_ok hDec32 hId32]; rfl
  have hRes8M : (match Driver.Project.resolve (some manifest8M) with
      | .ok r => Driver.imageStackBytesOf r.settings = 8388608 | .error _ => False) := by
    obtain ⟨id8M, hId8M⟩ := Option.isSome_iff_exists.mp hHash8M
    rw [Driver.Project.resolve_ok hDec8M hId8M]; rfl
  refine ⟨hRes1, hRes31, hRes32, hRes8M, ?_, by simp [Concrete.Premises.trustedBaseLines]⟩
  intro budget _
  have hLcb := lcbStackFact_notEstablished_of_frameBytes (budget := budget) add_checked_frameBytes
  have hLlvm := llvmStackFact_notEstablished budget
  exact ⟨hLcb.1, hLcb.2.1, hLcb.2.2.1, hLcb.2.2.2.2.1, hLcb.2.2.2.2.2.1, hLcb.2.2.2.2.2.2,
    hLlvm.1, hLlvm.2.1, hLlvm.2.2.1, hLlvm.2.2.2.2.1, hLlvm.2.2.2.2.2.1, hLlvm.2.2.2.2.2.2⟩

end ConcreteChecks.StageInterfaces.Backend.StackBound
