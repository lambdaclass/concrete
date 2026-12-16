import ConcreteSpec.CoreEquations
import Concrete.Driver.Build
import ConcreteChecks.StageInterfaces.Backend.StackBound.BodyFrame

/-!
# Controls of `[policy] max-stack-bytes`

Control 5 of `ConcreteChecks.StageInterfaces.Backend.StackBound`. `[policy] max-stack-bytes` of `1`,
`31`, `32` and `8388608` resolves through `Driver.Project.resolve` and `Driver.imageStackBytesOf`;
`Driver.productionProfile` keeps `maxImageStackBytes` at `Driver.productionImageStackBytes` (8 MiB)
on both backends; `Driver.build` succeeds on both for `fn main() -> u8 { return 20 + 22; }`; and on a
target without a final-image checker every such manifest is refused (`Driver.targetStackRefusal`).
The controls of the linked image are `ConcreteChecks.Evidence.ReplayStackPolicy`'s.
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

private def manifestPin : ByteArray := "language-rules-version = \"0.1\"\n".toUTF8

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

private theorem limits :
    (∀ entry ∈ [(manifest1, 1), (manifest31, 31), (manifest32, 32), (manifest8M, 8388608)],
      Driver.Project.stackLimitAt? (some entry.1) = some (entry.2, ⟨40, 55⟩)) ∧
      Driver.Project.stackLimitAt? (some manifestPin) = none := by
  decide +kernel

private theorem refused_without_checker (backend : BackendKind) :
    ∀ target ∈ [Backend.LCB.Target.x86_64Linux, .aarch64Macos],
      (∀ entry ∈ [(manifest1, 1), (manifest31, 31), (manifest32, 32), (manifest8M, 8388608)],
        Driver.targetStackRefusal (some entry.1) target backend =
          some (.stackBudget backend.displayName (.noChecker target) entry.2 ⟨40, 55⟩)) ∧
      Driver.targetStackRefusal none target backend = none ∧
      Driver.targetStackRefusal (some manifestPin) target backend = none := by
  intro target member
  have unchecked : Driver.checksImages target = false := by
    simp only [List.mem_cons, List.not_mem_nil, or_false] at member
    rcases member with rfl | rfl <;> rfl
  unfold Driver.targetStackRefusal
  rw [unchecked]
  refine ⟨fun entry member => ?_, rfl, ?_⟩
  · rw [limits.1 entry member]; rfl
  · rw [limits.2]; rfl

private theorem status_published :
    Concrete.Premises.stackBudgetStatus.render ∈ Concrete.Premises.trustedBaseLines :=
  List.mem_append_left _ (List.mem_append_right _ (.tail _ (.tail _ (.head _))))

/-- End-to-end B2 control: `[policy] max-stack-bytes` (`1`, `31`, `32`, `8388608`) resolves via
`Driver.Project.resolve` / `Driver.imageStackBytesOf`, and the limit's key is the third line's
(`Driver.Project.stackLimitAt?`); on a target without a final-image checker each of the four is
refused before any native job, on both backends, and no manifest without the key is; and
`Concrete.Premises.stackBudgetStatus`, rendered (`Prose.render`), is published in `Concrete.Premises.trustedBaseLines`. -/
theorem b2_manifest_and_target_refusals :
    (Driver.Project.resolve (some manifest1)).toOption.map
      (fun r => Driver.imageStackBytesOf r.settings) = some 1 ∧
    (Driver.Project.resolve (some manifest31)).toOption.map
      (fun r => Driver.imageStackBytesOf r.settings) = some 31 ∧
    (Driver.Project.resolve (some manifest32)).toOption.map
      (fun r => Driver.imageStackBytesOf r.settings) = some 32 ∧
    (Driver.Project.resolve (some manifest8M)).toOption.map
      (fun r => Driver.imageStackBytesOf r.settings) = some 8388608 ∧
    (∀ backend : BackendKind, ∀ target ∈ [Backend.LCB.Target.x86_64Linux, .aarch64Macos],
      (∀ entry ∈ [(manifest1, 1), (manifest31, 31), (manifest32, 32), (manifest8M, 8388608)],
        Driver.targetStackRefusal (some entry.1) target backend =
          some (.stackBudget backend.displayName (.noChecker target) entry.2 ⟨40, 55⟩)) ∧
      Driver.targetStackRefusal none target backend = none ∧
      Driver.targetStackRefusal (some manifestPin) target backend = none) ∧
    Concrete.Premises.stackBudgetStatus.render ∈ Concrete.Premises.trustedBaseLines := by
  have hDec1 : Driver.Project.decodeManifest manifest1 =
      .ok (⟨0, 1⟩, ⟨some ⟨⟨0, 1⟩, ⟨25, 30⟩⟩, none, some 1, []⟩) := by cbv
  have hHash1 : (Driver.Project.ManifestIdentity.of? (some manifest1)).isSome = true := by
    decide +kernel
  have hDec31 : Driver.Project.decodeManifest manifest31 =
      .ok (⟨0, 1⟩, ⟨some ⟨⟨0, 1⟩, ⟨25, 30⟩⟩, none, some 31, []⟩) := by cbv
  have hHash31 : (Driver.Project.ManifestIdentity.of? (some manifest31)).isSome = true := by
    decide +kernel
  have hDec32 : Driver.Project.decodeManifest manifest32 =
      .ok (⟨0, 1⟩, ⟨some ⟨⟨0, 1⟩, ⟨25, 30⟩⟩, none, some 32, []⟩) := by cbv
  have hHash32 : (Driver.Project.ManifestIdentity.of? (some manifest32)).isSome = true := by
    decide +kernel
  have hDec8M : Driver.Project.decodeManifest manifest8M =
      .ok (⟨0, 1⟩, ⟨some ⟨⟨0, 1⟩, ⟨25, 30⟩⟩, none, some 8388608, []⟩) := by cbv
  have hHash8M : (Driver.Project.ManifestIdentity.of? (some manifest8M)).isSome = true := by
    decide +kernel
  have hRes1 : (Driver.Project.resolve (some manifest1)).toOption.map
      (fun r => Driver.imageStackBytesOf r.settings) = some 1 := by
    obtain ⟨id1, hId1⟩ := Option.isSome_iff_exists.mp hHash1
    rw [Driver.Project.resolve_ok hDec1 hId1]; rfl
  have hRes31 : (Driver.Project.resolve (some manifest31)).toOption.map
      (fun r => Driver.imageStackBytesOf r.settings) = some 31 := by
    obtain ⟨id31, hId31⟩ := Option.isSome_iff_exists.mp hHash31
    rw [Driver.Project.resolve_ok hDec31 hId31]; rfl
  have hRes32 : (Driver.Project.resolve (some manifest32)).toOption.map
      (fun r => Driver.imageStackBytesOf r.settings) = some 32 := by
    obtain ⟨id32, hId32⟩ := Option.isSome_iff_exists.mp hHash32
    rw [Driver.Project.resolve_ok hDec32 hId32]; rfl
  have hRes8M : (Driver.Project.resolve (some manifest8M)).toOption.map
      (fun r => Driver.imageStackBytesOf r.settings) = some 8388608 := by
    obtain ⟨id8M, hId8M⟩ := Option.isSome_iff_exists.mp hHash8M
    rw [Driver.Project.resolve_ok hDec8M hId8M]; rfl
  exact ⟨hRes1, hRes31, hRes32, hRes8M, refused_without_checker, status_published⟩

end ConcreteChecks.StageInterfaces.Backend.StackBound
