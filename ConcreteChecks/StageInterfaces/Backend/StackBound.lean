import ConcreteSpec.CoreEquations
import Concrete.Parse
import Concrete.Slice0EndToEnd
import Concrete.Driver.Registry
import Concrete.Driver.Build
import Concrete.Backend.StackBound.Slice0
import ConcreteChecks.StageInterfaces.Slice0EndToEnd
import ConcreteChecks.KernelRefl

/-!
# Registered-Producer Stack-Bound Controls (Round 2)

Exercises `Concrete.Backend.StackBound`, `Concrete.Backend.StackBound.Slice0`, and
`Concrete.Driver.Build` through the registered Slice 0 compiler pipeline (reusing
`Concrete.Driver.KernelEval.runSparse`, `Driver.KernelEval.run_of_sparse`, and `Driver.run_erase`
with no duplicate pipeline helpers), LCB's real `compileFunction (lcbFunctionJob output.body)`,
the SCC-based O(|V| + |E|) call-graph analyzer, backend-parametric `FrameSizeSource`s, and
`[policy] max-stack-bytes` driver enforcement / `concrete facts`.

Controls covered:
1. Registered Slice 0 programs (exact-bound acceptance + `Slice0MachineSoundness` vs 1-byte
   over-limit refusal citing `MaxStackBytesAccepted@1` + 1-step MIR/assembly violation witness):
   - `fn main() -> u8 { return 20 + 22; }` (32 B `.checked`, 64 B `.unchecked`, cross-route at 32 B)
   - `fn main() -> u8 { return 42; }` (0 B on both routes)
   - `let a..c` multi-let phi-staging (64 B `.checked` with 63 B refusal, 192 B `.unchecked` with
     4 phi-staging slots and 191 B refusal)
2. Entry-order invariance & OD82 SCC controls (F1):
   - Reviewer's `a ↔ b` reproducer (`a: .bounded 3`, `b: .forbidden`) from `a`, `b`, wrapper `[a, b]`,
     wrapper `[b, a]`, wrapper `[a]`, and wrapper `[b]` — all yielding identical verdict & bound
   - Tight canonical `CallStack` witness on `a ↔ b` starting from `b`
   - Two-variant-in-same-SCC refusal (`.multipleComponentVariants`) from both entries
   - Distinct nested recursive SCCs (`{main}` calling `{f}`)
   - Unpermitted mutual recursion (`a ↔ b`, both `.forbidden`) from both entries
   - Direct self-recursion (forbidden & bounded), indirect, unresolved, foreign (unmodelled &
     premise-isolated), duplicate function
3. Linear-time scaling control (F5):
   - 30-layer diamond chain (62 functions, 122 edges, `2^31` paths) verified fast by `decide`
4. Backend-parametric `FrameSizeSource` controls (F2):
   - `lcbPlanFrameSource`, synthetic `finalLinkedBinary "llvm"`, and fail-closed
     `unavailableFrameSource "llvm"`
5. Manifest `[policy] max-stack-bytes` → `Driver.imageStackBytesOf` → `enforceLCBInputBudget`
   (accept vs exit-1 `POLICY` refusal citing `MaxStackBytesAccepted@1`) and `lcbStackFact` /
   `llvmStackFact` (F4).
-/

namespace ConcreteChecks.StageInterfaces.Backend.StackBound

open Concrete Concrete.Contracts Concrete.Interfaces
open Concrete.Backend.LCBJob (lcbFunctionJob)
open Concrete.Backend.StackBound
open ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan ConcreteSpec.Project
open ConcreteSpec.StageInterface ConcreteSpec.StageGrammar
open LeanCompilerBackend.Verified

/-- Extract an `.ok` witness from an `isSome` proof on `Except.toOption`. -/
private theorem except_ok_of_isSome {ε α : Type} {x : Except ε α} (h : x.toOption.isSome = true) :
    x = .ok (x.toOption.get h) := by
  cases x with
  | error _ => cases h
  | ok _ => rfl

/-- Extract the registered `Registry.pipeline` success directly from `Driver.KernelEval.runSparse`
via `Driver.KernelEval.run_of_sparse` and `Driver.run_erase` (no duplicate `afterParse` chain). -/
private theorem pipeline_ok_of_sparse {profile : Profile} (passes : Passes slice0 profile)
    (route : Route) (src : Source)
    (h : ((Driver.KernelEval.runSparse passes route src).bind Except.toOption).isSome = true) :
    (Registry.pipeline passes route).run src =
      .ok (((Driver.KernelEval.runSparse passes route src).bind Except.toOption).get h) := by
  revert h
  cases hSp : Driver.KernelEval.runSparse passes route src with
  | none => intro h; cases h
  | some res =>
    cases res with
    | error _ => intro h; cases h
    | ok out =>
      intro _
      have hRun : Driver.run passes route src = .ok out :=
        Driver.KernelEval.run_of_sparse hSp
      have hErase := Driver.run_erase passes route src
      rw [hRun] at hErase
      exact hErase.symm

/-- Derive `checkLCBInputBudget` acceptance algebraically once `(planFrame output.body).frameBytes`
is known, avoiding repeated kernel pipeline re-reduction. -/
private theorem checkLCBInputBudget_ok_of_frameBytes {profile : Profile} {entry : FnId}
    {output : LCBInput profile} {bound limit : Nat}
    (hFrame : (planFrame output.body).frameBytes = bound) (hLe : bound ≤ limit) :
    checkLCBInputBudget entry output limit = .ok ⟨entry, bound, limit, []⟩ := by
  unfold checkLCBInputBudget checkSlice0Budget checkBudgetWithSource checkAnalysisBudget
  rw [show analyzeWithSource lcbPlanFrameSource (slice0Skeleton entry output.body) entry =
    .ok ⟨entry, bound, []⟩ by rw [← hFrame]; exact analyzeSlice0_eq entry output.body]
  have hAcc : MaxStackBytesAccepted (limit, [], stackOnlyFacts entry (.ok ⟨entry, bound, []⟩)) := by
    change (decide (bound ≤ limit) && true) = true
    simp [hLe]
  have hIsOk := (checkClause_maxStackBytes_correct limit []
    (stackOnlyFacts entry (.ok ⟨entry, bound, []⟩))).mpr hAcc
  cases hChk : checkClause ⟨.maxStackBytes limit, []⟩
      (stackOnlyFacts entry (.ok ⟨entry, bound, []⟩)) with
  | error e => simp [hChk, Except.isOk, Except.toBool] at hIsOk
  | ok u => cases u; simp only [hChk]

/-- Derive `checkLCBInputBudget` over-limit refusal algebraically once
`(planFrame output.body).frameBytes` is known. -/
private theorem checkLCBInputBudget_err_of_frameBytes {profile : Profile} {entry : FnId}
    {output : LCBInput profile} {bound limit : Nat}
    (hFrame : (planFrame output.body).frameBytes = bound) (hGt : limit < bound) :
    ∃ refusal, checkLCBInputBudget entry output limit = .error refusal ∧
      refusal.boundBytes = some bound ∧ refusal.analysisError = none ∧
      refusal.ruleId = maxStackBytesPolicyRule := by
  cases hRes : checkLCBInputBudget entry output limit with
  | ok cert =>
    obtain ⟨report, hAn, hCertEq, hLe, _, _⟩ := checkAnalysisBudget_ok hRes
    rw [show analyzeWithSource lcbPlanFrameSource (slice0Skeleton entry output.body) entry =
      .ok ⟨entry, bound, []⟩ by rw [← hFrame]; exact analyzeSlice0_eq entry output.body] at hAn
    cases Except.ok.inj hAn
    rw [hCertEq] at hLe
    dsimp only at hLe
    omega
  | error refusal =>
    obtain ⟨_, hBound, hErr, hRule, _, _, _⟩ := slice0_refusal_sound hRes
    exact ⟨refusal, rfl, hFrame ▸ hBound, hErr, hRule⟩

/-! ## 1. Registered Slice 0 Controls: `fn main() -> u8 { return 20 + 22; }` (32 B / 64 B) -/

section Add20_22

set_option maxRecDepth 8192 in
private theorem addSparse_ok (route : Route) :
    ((Driver.KernelEval.runSparse Slice0EndToEnd.passes route Slice0EndToEnd.source).bind
      Except.toOption).isSome = true := by
  cases route <;> decide +kernel

private def addFast (route : Route) : LCBInput Slice0EndToEnd.profile :=
  ((Driver.KernelEval.runSparse Slice0EndToEnd.passes route Slice0EndToEnd.source).bind
    Except.toOption).get (addSparse_ok route)

private theorem addFast_eq_output (route : Route) :
    addFast route = Slice0EndToEnd.output route := by
  have h1 := pipeline_ok_of_sparse Slice0EndToEnd.passes route Slice0EndToEnd.source (addSparse_ok route)
  exact Except.ok.inj (h1.symm.trans (Slice0EndToEnd.ran route))

set_option maxRecDepth 8192 in
private theorem addCompiledFast_ok (route : Route) :
    (compileFunction (lcbFunctionJob (addFast route).body)).toOption.isSome = true := by
  cases route <;> decide +kernel

/-- Real LCB compiled artifact for `Slice0EndToEnd.output route` (`fn main() -> u8 { return 20 + 22; }`). -/
def addArtifact (route : Route) : FunctionArtifact :=
  (compileFunction (lcbFunctionJob (addFast route).body)).toOption.get (addCompiledFast_ok route)

theorem addCompiled (route : Route) :
    compileFunction (lcbFunctionJob (Slice0EndToEnd.output route).body) = .ok (addArtifact route) := by
  rw [← addFast_eq_output route]
  exact except_ok_of_isSome (addCompiledFast_ok route)

set_option maxRecDepth 8192 in
private theorem add_checked_frameBytes_fast :
    (planFrame (addFast .checked).body).frameBytes = 32 := by
  decide +kernel

set_option maxRecDepth 8192 in
private theorem add_unchecked_frameBytes_fast :
    (planFrame (addFast .unchecked).body).frameBytes = 64 := by
  decide +kernel

theorem add_checked_frameBytes :
    (planFrame (Slice0EndToEnd.output .checked).body).frameBytes = 32 := by
  rw [← addFast_eq_output .checked]; exact add_checked_frameBytes_fast

theorem add_unchecked_frameBytes :
    (planFrame (Slice0EndToEnd.output .unchecked).body).frameBytes = 64 := by
  rw [← addFast_eq_output .unchecked]; exact add_unchecked_frameBytes_fast

theorem add_checked_bound :
    analyzeSlice0 slice0EntryId (Slice0EndToEnd.output .checked).body = .ok ⟨slice0EntryId, 32, []⟩ := by
  rw [analyzeSlice0_eq, add_checked_frameBytes]

theorem add_unchecked_bound :
    analyzeSlice0 slice0EntryId (Slice0EndToEnd.output .unchecked).body = .ok ⟨slice0EntryId, 64, []⟩ := by
  rw [analyzeSlice0_eq, add_unchecked_frameBytes]

/-- Positive control (exact bound, `.checked`): `maxStackBytes = 32` is accepted. -/
theorem add_checked_exact_accepted :
    checkLCBInputBudget slice0EntryId (Slice0EndToEnd.output .checked) 32 =
      .ok ⟨slice0EntryId, 32, 32, []⟩ :=
  checkLCBInputBudget_ok_of_frameBytes add_checked_frameBytes (Nat.le_refl 32)

/-- Soundness theorem instantiated on the exact registered `.checked` output and LCB artifact. -/
theorem add_checked_exact_sound :
    Slice0MachineSoundness slice0EntryId (Slice0EndToEnd.output .checked).body (addArtifact .checked) 32
      ⟨slice0EntryId, 32, 32, []⟩ :=
  lcbInput_sound_lcb_machine (addCompiled .checked) add_checked_exact_accepted

/-- Negative control (over-limit by 1 byte, `.checked`): the EXACT same registered output fails
at `maxStackBytes = 31`, citing `MaxStackBytesAccepted@1`, refuting `MaxStackBytesAccepted`, and
witnessing a 1-step MIR and assembly exceedance over 31 bytes. -/
theorem add_checked_overlimit_witness :
    ∃ refusal,
      checkLCBInputBudget slice0EntryId (Slice0EndToEnd.output .checked) 31 = .error refusal ∧
      31 < (planFrame (Slice0EndToEnd.output .checked).body).frameBytes ∧
      refusal.boundBytes = some 32 ∧
      refusal.ruleId = maxStackBytesPolicyRule ∧
      validateRule refusal.ruleId = some registeredStackPolicyRule ∧
      ¬ MaxStackBytesAccepted (31, [],
          stackOnlyFacts slice0EntryId (analyzeSlice0 slice0EntryId (Slice0EndToEnd.output .checked).body)) ∧
      (∀ args s, Machine.EntryState (addArtifact .checked).code.stackMIR.parameters args
          (addArtifact .checked).code.stackMIR.layout.frameBytes false s →
        ∃ t, Machine.Step (Machine.stepMIR (addArtifact .checked).code.stackMIR) s t ∧
          31 < stackDepth t.data) ∧
      (∀ args s, Machine.EntryState (addArtifact .checked).code.assembly.parameters args
          (addArtifact .checked).code.assembly.frameBytes true s →
        ∃ t, Machine.Step (Machine.stepAssembly (addArtifact .checked).code.assembly) s t ∧
          31 < stackDepth t.data) := by
  obtain ⟨refusal, hErr, hBound, _, _⟩ :=
    checkLCBInputBudget_err_of_frameBytes add_checked_frameBytes (by omega : 31 < 32)
  obtain ⟨hLt, _, _, hRule, hVal, hNot, hMach⟩ := slice0_refusal_sound hErr
  obtain ⟨hMir, hAsm⟩ := hMach (addArtifact .checked) (addCompiled .checked)
  exact ⟨refusal, hErr, hLt, hBound, hRule, hVal, hNot, hMir, hAsm⟩

/-- Positive control (exact bound, `.unchecked`): `maxStackBytes = 64` is accepted and sound. -/
theorem add_unchecked_exact_accepted :
    checkLCBInputBudget slice0EntryId (Slice0EndToEnd.output .unchecked) 64 =
      .ok ⟨slice0EntryId, 64, 64, []⟩ :=
  checkLCBInputBudget_ok_of_frameBytes add_unchecked_frameBytes (Nat.le_refl 64)

theorem add_unchecked_exact_sound :
    Slice0MachineSoundness slice0EntryId (Slice0EndToEnd.output .unchecked).body (addArtifact .unchecked) 64
      ⟨slice0EntryId, 64, 64, []⟩ :=
  lcbInput_sound_lcb_machine (addCompiled .unchecked) add_unchecked_exact_accepted

/-- Negative control (over-limit by 1 byte, `.unchecked`): `maxStackBytes = 63` is refused
citing `MaxStackBytesAccepted@1`. -/
theorem add_unchecked_overlimit_refused :
    ∃ refusal,
      checkLCBInputBudget slice0EntryId (Slice0EndToEnd.output .unchecked) 63 = .error refusal ∧
      refusal.boundBytes = some 64 ∧
      refusal.ruleId = maxStackBytesPolicyRule ∧
      ¬ MaxStackBytesAccepted (63, [],
          stackOnlyFacts slice0EntryId (analyzeSlice0 slice0EntryId (Slice0EndToEnd.output .unchecked).body)) := by
  obtain ⟨refusal, hErr, hBound, _, hRule⟩ :=
    checkLCBInputBudget_err_of_frameBytes add_unchecked_frameBytes (by omega : 63 < 64)
  obtain ⟨_, _, _, _, _, hNot, _⟩ := slice0_refusal_sound hErr
  exact ⟨refusal, hErr, hBound, hRule, hNot⟩

/-- Cross-route budget separation: at 32 B, `.checked` (32 B) is accepted while `.unchecked`
(64 B) is refused with `MaxStackBytesAccepted@1` on the exact same `.con` source. -/
theorem add_unchecked_refused_at_32 :
    ∃ refusal,
      checkLCBInputBudget slice0EntryId (Slice0EndToEnd.output .unchecked) 32 = .error refusal ∧
      refusal.boundBytes = some 64 ∧
      refusal.ruleId = maxStackBytesPolicyRule := by
  obtain ⟨refusal, hErr, hBound, _, hRule⟩ :=
    checkLCBInputBudget_err_of_frameBytes add_unchecked_frameBytes (by omega : 32 < 64)
  exact ⟨refusal, hErr, hBound, hRule⟩

end Add20_22

/-! ## 2. Registered Slice 0 Zero-Frame Control: `fn main() -> u8 { return 42; }` (0 B) -/

section ZeroFrame

def constSource : Source :=
  ⟨Project.singleton mainSourcePath
    (SourceText.ofBytes "fn main() -> u8 { return 42; }".toUTF8.toList), ⟨0⟩, slice0⟩

set_option maxRecDepth 8192 in
private theorem constSparse_ok (route : Route) :
    ((Driver.KernelEval.runSparse Slice0EndToEnd.passes route constSource).bind
      Except.toOption).isSome = true := by
  cases route <;> decide +kernel

def constOutput (route : Route) : LCBInput Slice0EndToEnd.profile :=
  ((Driver.KernelEval.runSparse Slice0EndToEnd.passes route constSource).bind
    Except.toOption).get (constSparse_ok route)

theorem constRan (route : Route) :
    (Registry.pipeline Slice0EndToEnd.passes route).run constSource = .ok (constOutput route) :=
  pipeline_ok_of_sparse Slice0EndToEnd.passes route constSource (constSparse_ok route)

set_option maxRecDepth 8192 in
private theorem constCompiled_ok (route : Route) :
    (compileFunction (lcbFunctionJob (constOutput route).body)).toOption.isSome = true := by
  cases route <;> decide +kernel

def constArtifact (route : Route) : FunctionArtifact :=
  (compileFunction (lcbFunctionJob (constOutput route).body)).toOption.get (constCompiled_ok route)

theorem constCompiled (route : Route) :
    compileFunction (lcbFunctionJob (constOutput route).body) = .ok (constArtifact route) :=
  except_ok_of_isSome (constCompiled_ok route)

set_option maxRecDepth 8192 in
theorem const_frameBytes (route : Route) :
    (planFrame (constOutput route).body).frameBytes = 0 := by
  cases route <;> decide +kernel

/-- Zero-frame exactness control: `return 42;` compiles to a 0-byte frame on both routes,
passes even at `maxStackBytes = 0`, and meets `Slice0MachineSoundness`. -/
theorem const_zero_frame_accepted (route : Route) :
    checkLCBInputBudget slice0EntryId (constOutput route) 0 =
      .ok ⟨slice0EntryId, 0, 0, []⟩ :=
  checkLCBInputBudget_ok_of_frameBytes (const_frameBytes route) (Nat.le_refl 0)

theorem const_zero_frame_sound (route : Route) :
    Slice0MachineSoundness slice0EntryId (constOutput route).body (constArtifact route) 0
      ⟨slice0EntryId, 0, 0, []⟩ :=
  lcbInput_sound_lcb_machine (constCompiled route) (const_zero_frame_accepted route)

end ZeroFrame

/-! ## 3. Registered Slice 0 Multi-Let / Phi-Staging Control (64 B / 192 B) -/

section MultiLetPhi

def letSource : Source :=
  ⟨Project.singleton mainSourcePath
    (SourceText.ofBytes
      "fn main() -> u8 { let a: u8 = 10; let b: u8 = 20; let c: u8 = a + b; return c + 12; }".toUTF8.toList),
    ⟨0⟩, slice0⟩

abbrev letProfile : Profile := Concrete.Slice0EndToEnd.LCBProfile .aarch64Macos 16 4096 1000000

abbrev letPasses : Passes slice0 letProfile := Concrete.Slice0EndToEnd.passes letProfile

set_option maxRecDepth 16384 in
private theorem letSparse_ok (route : Route) :
    ((Driver.KernelEval.runSparse letPasses route letSource).bind Except.toOption).isSome = true := by
  cases route <;> decide +kernel

def letOutput (route : Route) : LCBInput letProfile :=
  ((Driver.KernelEval.runSparse letPasses route letSource).bind Except.toOption).get (letSparse_ok route)

theorem letRan (route : Route) :
    (Registry.pipeline letPasses route).run letSource = .ok (letOutput route) :=
  pipeline_ok_of_sparse letPasses route letSource (letSparse_ok route)

set_option maxRecDepth 16384 in
private theorem letCompiled_ok (route : Route) :
    (compileFunction (lcbFunctionJob (letOutput route).body)).toOption.isSome = true := by
  cases route <;> decide +kernel

def letArtifact (route : Route) : FunctionArtifact :=
  (compileFunction (lcbFunctionJob (letOutput route).body)).toOption.get (letCompiled_ok route)

theorem letCompiled (route : Route) :
    compileFunction (lcbFunctionJob (letOutput route).body) = .ok (letArtifact route) :=
  except_ok_of_isSome (letCompiled_ok route)

set_option maxRecDepth 16384 in
/-- Unchecked lowering of `let3` allocates 19 value slots and 4 phi-staging slots in `planFrame`,
yielding `((8 * (19 + 4) + 15) / 16) * 16 = 192` bytes (vs 64 bytes on `.checked`). -/
theorem let_unchecked_has_phi_staging :
    (planFrame (letOutput .unchecked).body).stageOffsets.size = 4 ∧
    (planFrame (letOutput .unchecked).body).frameBytes = 192 := by
  decide +kernel

set_option maxRecDepth 16384 in
theorem let_checked_frameBytes :
    (planFrame (letOutput .checked).body).frameBytes = 64 := by
  decide +kernel

theorem let_unchecked_exact_accepted :
    checkLCBInputBudget slice0EntryId (letOutput .unchecked) 192 =
      .ok ⟨slice0EntryId, 192, 192, []⟩ :=
  checkLCBInputBudget_ok_of_frameBytes let_unchecked_has_phi_staging.2 (Nat.le_refl 192)

theorem let_unchecked_exact_sound :
    Slice0MachineSoundness slice0EntryId (letOutput .unchecked).body (letArtifact .unchecked) 192
      ⟨slice0EntryId, 192, 192, []⟩ :=
  lcbInput_sound_lcb_machine (letCompiled .unchecked) let_unchecked_exact_accepted

theorem let_unchecked_overlimit_witness :
    ∃ refusal,
      checkLCBInputBudget slice0EntryId (letOutput .unchecked) 191 = .error refusal ∧
      191 < (planFrame (letOutput .unchecked).body).frameBytes ∧
      refusal.boundBytes = some 192 ∧
      refusal.ruleId = maxStackBytesPolicyRule ∧
      (∀ args s, Machine.EntryState (letArtifact .unchecked).code.assembly.parameters args
          (letArtifact .unchecked).code.assembly.frameBytes true s →
        ∃ t, Machine.Step (Machine.stepAssembly (letArtifact .unchecked).code.assembly) s t ∧
          191 < stackDepth t.data) := by
  obtain ⟨refusal, hErr, hBound, _, hRule⟩ :=
    checkLCBInputBudget_err_of_frameBytes let_unchecked_has_phi_staging.2 (by omega : 191 < 192)
  obtain ⟨hLt, _, _, _, _, _, hMach⟩ := slice0_refusal_sound hErr
  obtain ⟨_, hAsm⟩ := hMach (letArtifact .unchecked) (letCompiled .unchecked)
  exact ⟨refusal, hErr, hLt, hBound, hRule, hAsm⟩

theorem let_checked_exact_accepted :
    checkLCBInputBudget slice0EntryId (letOutput .checked) 64 =
      .ok ⟨slice0EntryId, 64, 64, []⟩ :=
  checkLCBInputBudget_ok_of_frameBytes let_checked_frameBytes (Nat.le_refl 64)

theorem let_checked_exact_sound :
    Slice0MachineSoundness slice0EntryId (letOutput .checked).body (letArtifact .checked) 64
      ⟨slice0EntryId, 64, 64, []⟩ :=
  lcbInput_sound_lcb_machine (letCompiled .checked) let_checked_exact_accepted

/-- Negative control (F7: over-limit by 1 byte on `let .checked`): `64 B` fails at `63 B` with
`MaxStackBytesAccepted@1` and 1-step MIR/assembly violation witnesses. -/
theorem let_checked_overlimit_witness :
    ∃ refusal,
      checkLCBInputBudget slice0EntryId (letOutput .checked) 63 = .error refusal ∧
      63 < (planFrame (letOutput .checked).body).frameBytes ∧
      refusal.boundBytes = some 64 ∧
      refusal.ruleId = maxStackBytesPolicyRule ∧
      (∀ args s, Machine.EntryState (letArtifact .checked).code.stackMIR.parameters args
          (letArtifact .checked).code.stackMIR.layout.frameBytes false s →
        ∃ t, Machine.Step (Machine.stepMIR (letArtifact .checked).code.stackMIR) s t ∧
          63 < stackDepth t.data) ∧
      (∀ args s, Machine.EntryState (letArtifact .checked).code.assembly.parameters args
          (letArtifact .checked).code.assembly.frameBytes true s →
        ∃ t, Machine.Step (Machine.stepAssembly (letArtifact .checked).code.assembly) s t ∧
          63 < stackDepth t.data) := by
  obtain ⟨refusal, hErr, hBound, _, hRule⟩ :=
    checkLCBInputBudget_err_of_frameBytes let_checked_frameBytes (by omega : 63 < 64)
  obtain ⟨hLt, _, _, _, _, _, hMach⟩ := slice0_refusal_sound hErr
  obtain ⟨hMir, hAsm⟩ := hMach (letArtifact .checked) (letCompiled .checked)
  exact ⟨refusal, hErr, hLt, hBound, hRule, hMir, hAsm⟩

end MultiLetPhi

/-! ## 4. F1 Entry-Order Invariance, OD82 SCC Recursion, and Fail-Closed Call-Graph Controls -/

section CallGraphControls

private def fnId (name : String) : FnId := ⟨slice0EntryId.module, ⟨name⟩⟩

private def premForeign : PremiseId :=
  ⟨.foreignFunction, .package slice0EntryId.module.package ⟨⟨"concrete_rt_write_all"⟩⟩⟩

private def fnMain : FnId := fnId "main"
private def fnA : FnId := fnId "a"
private def fnB : FnId := fnId "b"
private def fnF : FnId := fnId "f"
private def fnG : FnId := fnId "g"
private def fnH : FnId := fnId "h"
private def fnWrapAB : FnId := fnId "wrap_ab"
private def fnWrapBA : FnId := fnId "wrap_ba"
private def fnWrapA : FnId := fnId "wrap_a"
private def fnWrapB : FnId := fnId "wrap_b"

/-- Reviewer's F1 reproducer: mutual recursion `a ↔ b` where `a` declares the component's sole
OD82 measure `.bounded 3` and `b` is `.forbidden`, with exit `b → h`.
* `maxInEdge({a, b}) = max(32 + 16, 48 + 16) = 64`
* `maxExit({a, b}) = max(32, 48 + 16 + 16) = 80`
* `compBound({a, b}) = 3 * 64 + 80 = 272` bytes
Every entry order (`a`, `b`, `wrap [a, b]`, `wrap [b, a]`, `wrap [a]`, `wrap [b]`) MUST produce
the exact same verdict and bound! -/
private def mutualOrderGraph : CallGraph :=
  { functions :=
      [ { id := fnA, frameBytes := 32, recursion := .bounded 3,
          calls := [.direct fnB 16] }
      , { id := fnB, frameBytes := 48, recursion := .forbidden,
          calls := [.direct fnA 16, .direct fnH 16] }
      , { id := fnH, frameBytes := 16, recursion := .forbidden, calls := [] }
      , { id := fnWrapAB, frameBytes := 16, recursion := .forbidden,
          calls := [.direct fnA 16, .direct fnB 16] }
      , { id := fnWrapBA, frameBytes := 16, recursion := .forbidden,
          calls := [.direct fnB 16, .direct fnA 16] }
      , { id := fnWrapA, frameBytes := 16, recursion := .forbidden,
          calls := [.direct fnA 16] }
      , { id := fnWrapB, frameBytes := 16, recursion := .forbidden,
          calls := [.direct fnB 16] } ] }

theorem f1_reproducer_entry_a :
    analyzeCallGraph mutualOrderGraph fnA = .ok ⟨fnA, 272, []⟩ := by
  decide

theorem f1_reproducer_entry_b :
    analyzeCallGraph mutualOrderGraph fnB = .ok ⟨fnB, 272, []⟩ := by
  decide

theorem f1_reproducer_wrapper_ab :
    analyzeCallGraph mutualOrderGraph fnWrapAB = .ok ⟨fnWrapAB, 304, []⟩ := by
  decide

theorem f1_reproducer_wrapper_ba :
    analyzeCallGraph mutualOrderGraph fnWrapBA = .ok ⟨fnWrapBA, 304, []⟩ := by
  decide

theorem f1_reproducer_wrapper_a :
    analyzeCallGraph mutualOrderGraph fnWrapA = .ok ⟨fnWrapA, 304, []⟩ := by
  decide

theorem f1_reproducer_wrapper_b :
    analyzeCallGraph mutualOrderGraph fnWrapB = .ok ⟨fnWrapB, 304, []⟩ := by
  decide

/-- Policy acceptance and 1-byte over-limit refusal agree from both `a` and `b`. -/
theorem f1_reproducer_budget_entry_b :
    checkStackBudget mutualOrderGraph fnB 272 [] = .ok ⟨fnB, 272, 272, []⟩ ∧
    checkStackBudget mutualOrderGraph fnB 271 [] =
      .error ⟨⟨fnB, .maxStackBytes 271, .function, .contradicted⟩, some 272, none⟩ := by
  decide

/-- Concrete dynamic `CallStack` entering `a ↔ b` at `b` (`b → a → b → a → b`? No, 3 in-SCC edges:
`b → a → b → a` exiting to leaf, or `a → b → a → b → h`: 3 in-SCC edges + exit `b → h` =
`48+16 + 32+16 + 48+16 + 32 = 208 ≤ 272` starting at `b`!) instantiating
`checkStackBudget_callStack_sound` with canonical `SameSCC` `RespectsRecursion`. -/
theorem f1_reproducer_callStack_from_b :
    let cs : CallStack :=
      .frame fnB 48 16 (.frame fnA 32 16 (.frame fnB 48 16 (.leaf fnA 32)))
    cs.totalBytes = 208 ∧ cs.totalBytes ≤ 272 := by
  let cs : CallStack :=
    .frame fnB 48 16 (.frame fnA 32 16 (.frame fnB 48 16 (.leaf fnA 32)))
  have hAB : DirectEdge mutualOrderGraph fnA fnB :=
    ⟨{ id := fnA, frameBytes := 32, recursion := .bounded 3, calls := [.direct fnB 16] }, 16,
      by decide, List.Mem.head _⟩
  have hBA : DirectEdge mutualOrderGraph fnB fnA :=
    ⟨{ id := fnB, frameBytes := 48, recursion := .forbidden,
       calls := [.direct fnA 16, .direct fnH 16] }, 16, by decide, List.Mem.head _⟩
  have hSameAB : SameSCC mutualOrderGraph fnA fnB :=
    ⟨.step hAB (.refl _), .step hBA (.refl _)⟩
  have hSameBA : SameSCC mutualOrderGraph fnB fnA := hSameAB.symm
  have hLookA : mutualOrderGraph.lookup fnA =
      some { id := fnA, frameBytes := 32, recursion := .bounded 3, calls := [.direct fnB 16] } := by
    decide
  have hVal : cs.Valid mutualOrderGraph := by
    simp [cs, CallStack.Valid, mutualOrderGraph, CallGraph.lookup, CallStack.root,
      fnA, fnB, fnH, fnId]
  have hRec : cs.RespectsRecursion mutualOrderGraph := by
    refine ⟨?_, ?_, ?_, trivial⟩
    · intro k hPref
      cases hPref with
      | single => exact .inl rfl
      | step _ h1 =>
        cases h1 with
        | single => exact .inr ⟨fnA, _, 3, hSameBA, hLookA, rfl, by omega⟩
        | step _ h2 =>
          cases h2 with
          | single => exact .inr ⟨fnA, _, 3, hSameBA, hLookA, rfl, by omega⟩
          | step _ h3 =>
            cases h3 with
            | single => exact .inr ⟨fnA, _, 3, hSameBA, hLookA, rfl, by omega⟩
    · intro k hPref
      cases hPref with
      | single => exact .inl rfl
      | step _ h1 =>
        cases h1 with
        | single => exact .inr ⟨fnA, _, 3, SameSCC.refl _ _, hLookA, rfl, by omega⟩
        | step _ h2 =>
          cases h2 with
          | single => exact .inr ⟨fnA, _, 3, SameSCC.refl _ _, hLookA, rfl, by omega⟩
    · intro k hPref
      cases hPref with
      | single => exact .inl rfl
      | step _ h1 =>
        cases h1 with
        | single => exact .inr ⟨fnA, _, 3, hSameBA, hLookA, rfl, by omega⟩
  have hBound := (checkStackBudget_callStack_sound f1_reproducer_budget_entry_b.1 rfl hVal hRec).1
  exact ⟨rfl, hBound⟩

/-- OD82 two-variants-in-same-SCC refusal: both `a` and `b` declare `.bounded` in the same SCC
`{a, b}`, so `analyzeCallGraph` refuses fail-closed with `.multipleComponentVariants [fnA, fnB]`
regardless of whether entered at `a` or `b`. -/
private def twoVariantsSameSCCGraph : CallGraph :=
  { functions :=
      [ { id := fnA, frameBytes := 32, recursion := .bounded 2,
          calls := [.direct fnB 16] }
      , { id := fnB, frameBytes := 48, recursion := .bounded 1,
          calls := [.direct fnB 16, .direct fnA 16] } ] }

theorem od82_multiple_variants_refused_from_both_entries :
    analyzeCallGraph twoVariantsSameSCCGraph fnA = .error (.multipleComponentVariants [fnA, fnB]) ∧
    analyzeCallGraph twoVariantsSameSCCGraph fnB = .error (.multipleComponentVariants [fnA, fnB]) ∧
    checkStackBudget twoVariantsSameSCCGraph fnA 4096 [] =
      .error ⟨⟨fnA, .maxStackBytes 4096, .function, .unknown⟩, none,
        some (.multipleComponentVariants [fnA, fnB])⟩ := by
  decide

/-- Distinct nested recursive SCCs: outer SCC `{main}` (`.bounded 2`, self-loop + call to `f`)
calling inner SCC `{f}` (`.bounded 1`, self-loop + call to `h`):
* inner SCC `{f}`: `1 * (48 + 16) + (48 + 16 + 16) = 144` B
* outer SCC `{main}`: `2 * (32 + 16) + (32 + 16 + 144) = 288` B -/
private def nestedSCCGraph : CallGraph :=
  { functions :=
      [ { id := fnMain, frameBytes := 32, recursion := .bounded 2,
          calls := [.direct fnMain 16, .direct fnF 16] }
      , { id := fnF, frameBytes := 48, recursion := .bounded 1,
          calls := [.direct fnF 16, .direct fnH 16] }
      , { id := fnH, frameBytes := 16, recursion := .forbidden, calls := [] } ] }

theorem nested_scc_exact_and_overlimit :
    checkStackBudget nestedSCCGraph fnMain 288 [] = .ok ⟨fnMain, 288, 288, []⟩ ∧
    checkStackBudget nestedSCCGraph fnMain 287 [] =
      .error ⟨⟨fnMain, .maxStackBytes 287, .function, .contradicted⟩, some 288, none⟩ := by
  decide

/-- Acyclic diamond: `main (32)` → `f (48, ov 16)` → `h (64, ov 16)` (176 B) vs
`main (32)` → `g (80, ov 16)` → `h (64, ov 16)` (208 B). Worst-case bound = 208 B. -/
private def diamondGraph : CallGraph :=
  { functions :=
      [ { id := fnMain, frameBytes := 32, recursion := .forbidden,
          calls := [.direct fnF 16, .direct fnG 16] }
      , { id := fnF, frameBytes := 48, recursion := .forbidden,
          calls := [.direct fnH 16] }
      , { id := fnG, frameBytes := 80, recursion := .forbidden,
          calls := [.direct fnH 16] }
      , { id := fnH, frameBytes := 64, recursion := .forbidden, calls := [] } ] }

theorem diamond_exact_bound :
    checkStackBudget diamondGraph fnMain 208 [] = .ok ⟨fnMain, 208, 208, []⟩ := by
  decide

theorem diamond_overlimit_refused :
    checkStackBudget diamondGraph fnMain 207 [] =
      .error ⟨⟨fnMain, .maxStackBytes 207, .function, .contradicted⟩, some 208, none⟩ := by
  decide

theorem diamond_callStack_tight :
    let cs : CallStack := .frame fnMain 32 16 (.frame fnG 80 16 (.leaf fnH 64))
    cs.totalBytes = 208 ∧ cs.totalBytes ≤ 208 := by
  let cs : CallStack := .frame fnMain 32 16 (.frame fnG 80 16 (.leaf fnH 64))
  have hVal : cs.Valid diamondGraph := by
    simp [cs, CallStack.Valid, diamondGraph, CallGraph.lookup, CallStack.root,
      fnMain, fnF, fnG, fnH, fnId]
  -- Every node in `diamondGraph` is in its own singleton SCC, so `InSCCPrefix` can only have `k = 0`.
  have hNoOutH : ∀ u, DirectEdge diamondGraph fnH u → False := by
    intro u ⟨fn, ov, hLook, hCall⟩
    have hEq : fn = ⟨fnH, 64, .forbidden, []⟩ := by
      have h : diamondGraph.lookup fnH = some ⟨fnH, 64, .forbidden, []⟩ := by decide
      rw [h] at hLook; exact (Option.some.inj hLook).symm
    subst hEq; cases hCall
  have hNoBackG : ¬ Reachable diamondGraph fnH fnG := by
    intro hR
    generalize h1 : fnH = a at hR
    generalize h2 : fnG = b at hR
    cases hR with
    | refl => exact (by decide : fnH ≠ fnG) (h1.trans h2.symm)
    | step e _ => subst h1; exact hNoOutH _ e
  have hNoBackMain : ¬ Reachable diamondGraph fnG fnMain := by
    intro hR
    generalize h1 : fnG = a at hR
    generalize h2 : fnMain = b at hR
    cases hR with
    | refl => exact (by decide : fnG ≠ fnMain) (h1.trans h2.symm)
    | step e hR2 =>
      subst h1; subst h2
      rcases e with ⟨fn, ov, hLook, hCall⟩
      have hEq : fn = ⟨fnG, 80, .forbidden, [.direct fnH 16]⟩ := by
        have h : diamondGraph.lookup fnG = some ⟨fnG, 80, .forbidden, [.direct fnH 16]⟩ := by decide
        rw [h] at hLook; exact (Option.some.inj hLook).symm
      subst hEq
      have hSite := List.mem_singleton.mp hCall
      cases hSite
      generalize h3 : fnH = c at hR2
      generalize h4 : fnMain = d at hR2
      cases hR2 with
      | refl => exact (by decide : fnH ≠ fnMain) (h3.trans h4.symm)
      | step e2 _ => subst h3; exact hNoOutH _ e2
  have hRec : cs.RespectsRecursion diamondGraph := by
    refine ⟨?_, ?_, trivial⟩
    · intro k hPref
      cases hPref with
      | single => exact .inl rfl
      | step _ h1 =>
        cases h1 with
        | single => rename_i hSame; exact (hNoBackMain hSame.2).elim
        | step hSame _ => exact (hNoBackMain hSame.2).elim
    · intro k hPref
      cases hPref with
      | single => exact .inl rfl
      | step _ h1 =>
        cases h1 with
        | single => rename_i hSame; exact (hNoBackG hSame.2).elim
  have hBound := (checkStackBudget_callStack_sound diamond_exact_bound rfl hVal hRec).1
  exact ⟨rfl, hBound⟩

/-- Direct recursion without variant permission is refused fail-closed citing
`MaxStackBytesAccepted@1`. -/
private def forbiddenSelfRecGraph : CallGraph :=
  { functions :=
      [ { id := fnMain, frameBytes := 32, recursion := .forbidden,
          calls := [.direct fnMain 16] } ] }

theorem forbidden_self_rec_refused :
    checkStackBudget forbiddenSelfRecGraph fnMain 4096 [] =
      .error ⟨⟨fnMain, .maxStackBytes 4096, .function, .unknown⟩, none,
        some (.unboundedRecursion [fnMain])⟩ := by
  decide

theorem forbidden_self_rec_cites_rule :
    (StackBudgetRefusal.mk ⟨fnMain, .maxStackBytes 4096, .function, .unknown⟩ none
      (some (.unboundedRecursion [fnMain]))).ruleId = maxStackBytesPolicyRule ∧
    ¬ MaxStackBytesAccepted (4096, [],
        stackOnlyFacts fnMain (analyzeCallGraph forbiddenSelfRecGraph fnMain)) := by
  refine ⟨rfl, ?_⟩
  intro hAcc
  have hOk := (checkStackBudget_isOk_iff forbiddenSelfRecGraph fnMain 4096 []).mpr hAcc
  rw [forbidden_self_rec_refused] at hOk
  cases hOk

/-- Direct recursion WITH declared variant depth `maxDepth = 3`:
`3 * (32 + 16) + 32 = 176` B (4 simultaneous activations). -/
private def boundedSelfRecGraph : CallGraph :=
  { functions :=
      [ { id := fnMain, frameBytes := 32, recursion := .bounded 3,
          calls := [.direct fnMain 16] } ] }

theorem bounded_self_rec_exact :
    checkStackBudget boundedSelfRecGraph fnMain 176 [] = .ok ⟨fnMain, 176, 176, []⟩ := by
  decide

theorem bounded_self_rec_overlimit :
    checkStackBudget boundedSelfRecGraph fnMain 175 [] =
      .error ⟨⟨fnMain, .maxStackBytes 175, .function, .contradicted⟩, some 176, none⟩ := by
  decide

theorem bounded_self_rec_callStack_tight :
    let cs : CallStack :=
      .frame fnMain 32 16 (.frame fnMain 32 16 (.frame fnMain 32 16 (.leaf fnMain 32)))
    cs.totalBytes = 176 ∧ cs.totalBytes ≤ 176 := by
  let cs : CallStack :=
    .frame fnMain 32 16 (.frame fnMain 32 16 (.frame fnMain 32 16 (.leaf fnMain 32)))
  have hLook : boundedSelfRecGraph.lookup fnMain =
      some ⟨fnMain, 32, .bounded 3, [.direct fnMain 16]⟩ := by decide
  have hVal : cs.Valid boundedSelfRecGraph := by
    simp [cs, CallStack.Valid, boundedSelfRecGraph, CallGraph.lookup, CallStack.root]
  have hRec : cs.RespectsRecursion boundedSelfRecGraph := by
    refine ⟨?_, ?_, ?_, trivial⟩
    · intro k hPref
      cases hPref with
      | single => exact .inl rfl
      | step _ h1 =>
        cases h1 with
        | single => exact .inr ⟨fnMain, _, 3, SameSCC.refl _ _, hLook, rfl, by omega⟩
        | step _ h2 =>
          cases h2 with
          | single => exact .inr ⟨fnMain, _, 3, SameSCC.refl _ _, hLook, rfl, by omega⟩
          | step _ h3 =>
            cases h3 with
            | single => exact .inr ⟨fnMain, _, 3, SameSCC.refl _ _, hLook, rfl, by omega⟩
    · intro k hPref
      cases hPref with
      | single => exact .inl rfl
      | step _ h1 =>
        cases h1 with
        | single => exact .inr ⟨fnMain, _, 3, SameSCC.refl _ _, hLook, rfl, by omega⟩
        | step _ h2 =>
          cases h2 with
          | single => exact .inr ⟨fnMain, _, 3, SameSCC.refl _ _, hLook, rfl, by omega⟩
    · intro k hPref
      cases hPref with
      | single => exact .inl rfl
      | step _ h1 =>
        cases h1 with
        | single => exact .inr ⟨fnMain, _, 3, SameSCC.refl _ _, hLook, rfl, by omega⟩
  have hBound := (checkStackBudget_callStack_sound bounded_self_rec_exact rfl hVal hRec).1
  exact ⟨rfl, hBound⟩

/-- Unpermitted mutual recursion `a ↔ b` is refused fail-closed with identical canonical component
list `[a, b]` from BOTH entry `a` and entry `b`. -/
private def forbiddenMutualGraph : CallGraph :=
  { functions :=
      [ { id := fnA, frameBytes := 32, recursion := .forbidden,
          calls := [.direct fnB 16] }
      , { id := fnB, frameBytes := 48, recursion := .forbidden,
          calls := [.direct fnA 16] } ] }

theorem forbidden_mutual_refused_both_entries :
    analyzeCallGraph forbiddenMutualGraph fnA = .error (.unboundedRecursion [fnA, fnB]) ∧
    analyzeCallGraph forbiddenMutualGraph fnB = .error (.unboundedRecursion [fnA, fnB]) := by
  decide

/-- Indirect call refuses fail-closed. -/
private def indirectCallGraph : CallGraph :=
  { functions :=
      [ { id := fnMain, frameBytes := 32, recursion := .forbidden, calls := [.indirect] } ] }

theorem indirect_call_refused :
    checkStackBudget indirectCallGraph fnMain 4096 [] =
      .error ⟨⟨fnMain, .maxStackBytes 4096, .function, .unknown⟩, none,
        some (.indirectCall fnMain)⟩ := by
  decide

/-- Unresolved callee refuses fail-closed. -/
private def unresolvedCallGraph : CallGraph :=
  { functions :=
      [ { id := fnMain, frameBytes := 32, recursion := .forbidden,
          calls := [.direct fnH 16] } ] }

theorem unresolved_call_refused :
    checkStackBudget unresolvedCallGraph fnMain 4096 [] =
      .error ⟨⟨fnMain, .maxStackBytes 4096, .function, .unknown⟩, none,
        some (.unresolvedCallee (some fnMain) fnH)⟩ := by
  decide

/-- Unmodelled foreign call (`boundBytes = none`) refuses fail-closed. -/
private def unmodelledForeignGraph : CallGraph :=
  { functions :=
      [ { id := fnMain, frameBytes := 32, recursion := .forbidden,
          calls := [.foreign "puts" 16 none] } ] }

theorem unmodelled_foreign_refused :
    checkStackBudget unmodelledForeignGraph fnMain 4096 [] =
      .error ⟨⟨fnMain, .maxStackBytes 4096, .function, .unknown⟩, none,
        some (.foreignCall fnMain "puts")⟩ := by
  decide

/-- Modelled foreign call isolates premise acceptance: rejected when `allowed = []`, accepted
at exact bound `32 + 16 + 128 = 176` when `allowed = [premForeign]`, refused at `175` even when
`premForeign` is allowed. -/
private def modelledForeignGraph : CallGraph :=
  { functions :=
      [ { id := fnMain, frameBytes := 32, recursion := .forbidden,
          calls := [.foreign "concrete_rt_write_all" 16 (some (128, premForeign))] } ] }

theorem modelled_foreign_premise_isolation :
    checkStackBudget modelledForeignGraph fnMain 176 [] =
      .error ⟨⟨fnMain, .maxStackBytes 176, .function, .unacceptedAssumption premForeign⟩,
        some 176, none⟩ ∧
    checkStackBudget modelledForeignGraph fnMain 176 [premForeign] =
      .ok ⟨fnMain, 176, 176, [premForeign]⟩ ∧
    checkStackBudget modelledForeignGraph fnMain 175 [premForeign] =
      .error ⟨⟨fnMain, .maxStackBytes 175, .function, .contradicted⟩, some 176, none⟩ := by
  decide

/-- Duplicate function entry in `CallGraph` refuses fail-closed. -/
private def duplicateFnGraph : CallGraph :=
  { functions :=
      [ { id := fnMain, frameBytes := 32, recursion := .forbidden, calls := [] }
      , { id := fnMain, frameBytes := 64, recursion := .forbidden, calls := [] } ] }

theorem duplicate_fn_refused :
    checkStackBudget duplicateFnGraph fnMain 4096 [] =
      .error ⟨⟨fnMain, .maxStackBytes 4096, .function, .unknown⟩, none,
        some (.duplicateFunction fnMain)⟩ := by
  decide

/-! ## 5. F5 Scaling Control: 30-Layer Diamond Chain (`2^31` Paths, Linear-Time Memoized DP) -/

/-- Build an `N`-layer diamond chain: `root (16)` → `(L_0, R_0)` → ... → `(L_{N-1}, R_{N-1})`
→ `sink (16)` with `2 * N + 2` nodes, `4 * N + 2` edges, and `2^(N + 1)` distinct call paths.
Each `L_i` has frame `16` and each `R_i` has frame `32`, all call overheads `16`.
Exact worst-case bound = `16 + 16 + N * (32 + 16) + 16 = 48 * N + 48`. -/
private def diamondChain (layers : Nat) : CallGraph :=
  let sinkId := fnId "sink"
  let lId (k : Nat) := fnId s!"L_{k}"
  let rId (k : Nat) := fnId s!"R_{k}"
  let layerNodes (k : Nat) : List FunctionSummary :=
    let nextCalls :=
      if k + 1 == layers then [.direct sinkId 16]
      else [.direct (lId (k + 1)) 16, .direct (rId (k + 1)) 16]
    [ { id := lId k, frameBytes := 16, recursion := .forbidden, calls := nextCalls }
    , { id := rId k, frameBytes := 32, recursion := .forbidden, calls := nextCalls } ]
  let rootCalls :=
    if layers == 0 then [.direct sinkId 16]
    else [.direct (lId 0) 16, .direct (rId 0) 16]
  let rootNode : FunctionSummary :=
    { id := fnMain, frameBytes := 16, recursion := .forbidden, calls := rootCalls }
  let sinkNode : FunctionSummary :=
    { id := sinkId, frameBytes := 16, recursion := .forbidden, calls := [] }
  { functions := rootNode :: ((List.range layers).flatMap layerNodes) ++ [sinkNode] }

set_option maxRecDepth 16384 in
/-- F5 control: 30-layer diamond chain (62 functions, 122 edges, `2^31 > 2.1 billion` paths)
computes the exact bound `48 * 30 + 48 = 1488` bytes in O(|V| + |E|) time. -/
theorem f5_diamond_chain_30_fast :
    analyzeCallGraph (diamondChain 30) fnMain = .ok ⟨fnMain, 1488, []⟩ ∧
    checkStackBudget (diamondChain 30) fnMain 1488 [] = .ok ⟨fnMain, 1488, 1488, []⟩ ∧
    checkStackBudget (diamondChain 30) fnMain 1487 [] =
      .error ⟨⟨fnMain, .maxStackBytes 1487, .function, .contradicted⟩, some 1488, none⟩ := by
  decide +kernel

/-! ## 6. F2 Backend-Parametric `FrameSizeSource` Controls -/

private def twoFnSkeleton : CallGraphSkeleton Nat :=
  { functions :=
      [ { id := fnMain, payload := 48, recursion := .forbidden, calls := [.direct fnH] }
      , { id := fnH, payload := 64, recursion := .forbidden, calls := [] } ] }

private def mockLinkedLLVMFrameSource : FrameSizeSource Nat where
  kind := .finalLinkedBinary "llvm"
  frameBytes := fun n => some n
  callOverhead := fun _ _ => 16
  sourcePremises := []

/-- Backend-parametric analyzer accepts a linked-binary `FrameSizeSource` (exact 128 B bound)
and fails closed with `.missingFrameSize` on `unavailableFrameSource "llvm"`. -/
theorem f2_backend_parametric_sources :
    checkBudgetWithSource mockLinkedLLVMFrameSource twoFnSkeleton fnMain 128 [] =
      .ok ⟨fnMain, 128, 128, []⟩ ∧
    checkBudgetWithSource mockLinkedLLVMFrameSource twoFnSkeleton fnMain 127 [] =
      .error ⟨⟨fnMain, .maxStackBytes 127, .function, .contradicted⟩, some 128, none⟩ ∧
    checkBudgetWithSource (unavailableFrameSource "llvm") twoFnSkeleton fnMain 4096 [] =
      .error ⟨⟨fnMain, .maxStackBytes 4096, .function, .unknown⟩, none,
        some (.missingFrameSize fnMain)⟩ := by
  decide

/-! ## 7. F4 Manifest → Driver Enforcement → `concrete facts` Controls -/

private theorem lcbStackFact_of_frameBytes {profile : Profile} {output : LCBInput profile}
    {bound budget : Nat} (hFrame : (planFrame output.body).frameBytes = bound) :
    (Driver.lcbStackFact output budget).boundBytes = some bound ∧
    (Driver.lcbStackFact output budget).accepted = decide (bound ≤ budget) ∧
    (Driver.lcbStackFact output budget).rule = maxStackBytesPolicyRule := by
  have hAn : analyzeSlice0 slice0EntryId output.body = .ok ⟨slice0EntryId, bound, []⟩ := by
    rw [analyzeSlice0_eq, hFrame]
  unfold Driver.lcbStackFact
  dsimp only
  rw [hAn]
  by_cases hLe : bound ≤ budget
  · rw [checkLCBInputBudget_ok_of_frameBytes hFrame hLe]
    simp [hLe, stackPolicyRule]
  · obtain ⟨ref, hErr, _, _, _⟩ :=
      checkLCBInputBudget_err_of_frameBytes hFrame (by omega : budget < bound)
    rw [hErr]
    simp [hLe, stackPolicyRule]

private theorem enforceLCBInputBudget_of_frameBytes_ok {profile : Profile} {output : LCBInput profile}
    {bound budget : Nat} (hFrame : (planFrame output.body).frameBytes = bound) (hLe : bound ≤ budget) :
    enforceLCBInputBudget output budget = .ok ⟨slice0EntryId, bound, budget, []⟩ := by
  unfold enforceLCBInputBudget
  rw [checkLCBInputBudget_ok_of_frameBytes hFrame hLe]

private theorem enforceLCBInputBudget_of_frameBytes_err {profile : Profile} {output : LCBInput profile}
    {bound budget : Nat} (hFrame : (planFrame output.body).frameBytes = bound) (hGt : budget < bound) :
    ∃ r, enforceLCBInputBudget output budget = .error r ∧
      r.exitCode = 1 ∧ r.code = "POLICY" ∧
      (r.diagnosticAt maxStackBytesPolicyRule).isSome = true := by
  obtain ⟨ref, hChk, _, _, _⟩ := checkLCBInputBudget_err_of_frameBytes hFrame hGt
  cases hE : enforceLCBInputBudget output budget with
  | ok c =>
    have := enforceLCBInputBudget_ok hE
    rw [hChk] at this; cases this
  | error r =>
    obtain ⟨hExit, hCode, hDiag, _, _⟩ := enforceLCBInputBudget_refusal hE
    exact ⟨r, rfl, hExit, hCode, hDiag⟩

private def manifest32 : ByteArray :=
  "language-rules-version = \"0.1\"\n[policy]\nmax-stack-bytes = 32\n".toUTF8

private def manifest31 : ByteArray :=
  "language-rules-version = \"0.1\"\n[policy]\nmax-stack-bytes = 31\n".toUTF8

/-- End-to-end F4 control: `[policy] max-stack-bytes` decoded by `Driver.Project.resolve` threads
through `Driver.imageStackBytesOf` into `enforceLCBInputBudget` (accepting at 32 B, refusing at
31 B with exit code `1`, `POLICY`, and `MaxStackBytesAccepted@1`), and into `lcbStackFact` /
`llvmStackFact` for `concrete facts`. -/
theorem f4_manifest_enforcement_and_facts :
    (match Driver.Project.resolve (some manifest32) with
     | .ok r => Driver.imageStackBytesOf r.settings = 32
     | .error _ => False) ∧
    (match Driver.Project.resolve (some manifest31) with
     | .ok r => Driver.imageStackBytesOf r.settings = 31
     | .error _ => False) ∧
    enforceLCBInputBudget (Slice0EndToEnd.output .checked) 32 =
      .ok ⟨slice0EntryId, 32, 32, []⟩ ∧
    (∃ r, enforceLCBInputBudget (Slice0EndToEnd.output .checked) 31 = .error r ∧
      r.exitCode = 1 ∧ r.code = "POLICY" ∧
      (r.diagnosticAt maxStackBytesPolicyRule).isSome = true) ∧
    (Driver.lcbStackFact (Slice0EndToEnd.output .checked) 32).boundBytes = some 32 ∧
    (Driver.lcbStackFact (Slice0EndToEnd.output .checked) 32).accepted = true ∧
    (Driver.lcbStackFact (Slice0EndToEnd.output .checked) 31).boundBytes = some 32 ∧
    (Driver.lcbStackFact (Slice0EndToEnd.output .checked) 31).accepted = false ∧
    (Driver.lcbStackFact (Slice0EndToEnd.output .checked) 31).rule = maxStackBytesPolicyRule ∧
    (Driver.llvmStackFact 32).status = "notEstablished" ∧
    (Driver.llvmStackFact 32).boundBytes = none ∧
    (Driver.llvmStackFact 32).accepted = false ∧
    (Driver.llvmStackFact 32).rule = maxStackBytesPolicyRule := by
  have hDec32 : Driver.Project.decodeManifest manifest32 =
      .ok (⟨0, 1⟩, ⟨some ⟨⟨0, 1⟩, ⟨25, 30⟩⟩, none, some 32⟩) := by
    cbv
  have hHash32 : (Driver.Project.ManifestIdentity.of? (some manifest32)).isSome = true := by
    decide +kernel
  have hDec31 : Driver.Project.decodeManifest manifest31 =
      .ok (⟨0, 1⟩, ⟨some ⟨⟨0, 1⟩, ⟨25, 30⟩⟩, none, some 31⟩) := by
    cbv
  have hHash31 : (Driver.Project.ManifestIdentity.of? (some manifest31)).isSome = true := by
    decide +kernel
  have hRes32 : (match Driver.Project.resolve (some manifest32) with
      | .ok r => Driver.imageStackBytesOf r.settings = 32
      | .error _ => False) := by
    obtain ⟨id32, hId32⟩ := Option.isSome_iff_exists.mp hHash32
    rw [Driver.Project.resolve_ok hDec32 hId32]
    rfl
  have hRes31 : (match Driver.Project.resolve (some manifest31) with
      | .ok r => Driver.imageStackBytesOf r.settings = 31
      | .error _ => False) := by
    obtain ⟨id31, hId31⟩ := Option.isSome_iff_exists.mp hHash31
    rw [Driver.Project.resolve_ok hDec31 hId31]
    rfl
  have hFact32 := lcbStackFact_of_frameBytes (budget := 32) add_checked_frameBytes
  have hFact31 := lcbStackFact_of_frameBytes (budget := 31) add_checked_frameBytes
  have hLlvm : (Driver.llvmStackFact 32).status = "notEstablished" ∧
      (Driver.llvmStackFact 32).boundBytes = none ∧
      (Driver.llvmStackFact 32).accepted = false ∧
      (Driver.llvmStackFact 32).rule = maxStackBytesPolicyRule := by
    decide
  exact ⟨hRes32, hRes31,
    enforceLCBInputBudget_of_frameBytes_ok add_checked_frameBytes (Nat.le_refl 32),
    enforceLCBInputBudget_of_frameBytes_err add_checked_frameBytes (by omega : 31 < 32),
    hFact32.1, hFact32.2.1, hFact31.1, hFact31.2.1, hFact31.2.2,
    hLlvm.1, hLlvm.2.1, hLlvm.2.2.1, hLlvm.2.2.2⟩

end CallGraphControls

end ConcreteChecks.StageInterfaces.Backend.StackBound
