import Lean.Elab.Command
import ConcreteSpec.CoreEquations
import Concrete.Parse
import Concrete.Premises
import Concrete.Slice0EndToEnd
import Concrete.Driver.Registry
import Concrete.Driver.Build
import Concrete.Backend.StackBound.Slice0
import ConcreteChecks.StageInterfaces.Slice0EndToEnd
import ConcreteChecks.KernelRefl

/-!
# Registered-Producer Stack-Bound Controls (Round 3)

Exercises `Concrete.Backend.StackBound`, `Concrete.Backend.StackBound.Slice0`, and
`Concrete.Driver.Build` through the registered Slice 0 compiler pipeline (reusing
`Concrete.Driver.KernelEval.runSparse`, `Driver.KernelEval.run_of_sparse`, `Driver.run_erase`,
and `ConcreteChecks.except_ok_of_isSome`), LCB's real `compileFunction (lcbFunctionJob output.body)`,
the SCC-based call-graph analyzer, backend-parametric `FrameSizeSource`s, and
the 2026-12-09 interim Coordinator Ruling for `[policy] max-stack-bytes`.

Controls covered:
1. Registered Slice 0 internal LCB `concrete_body` body-frame controls (`analyzeSlice0BodyFrame`,
   `Slice0BodyFrameSoundness`, and 1-step MIR/assembly tightness witnesses — strictly internal body
   frame bytes excluding return address, saved frame pointer, `main`, `concrete_rt_write_all`,
   startup, and libc; never compared against `[policy] max-stack-bytes`):
   - `fn main() -> u8 { return 20 + 22; }` (32 B `.checked`, 64 B `.unchecked`)
   - `fn main() -> u8 { return 42; }` (0 B on both routes)
   - `let a..c` multi-let phi-staging (64 B `.checked`, 192 B `.unchecked` with 4 phi-staging slots)
2. Entry-order invariance, OD82 SCC, and rule-ID controls:
   - `a ↔ b` reproducer (`a: .bounded 3`, `b: .forbidden`) from `a`, `b`, wrapper `[a, b]`,
     wrapper `[b, a]`, wrapper `[a]`, and wrapper `[b]`: `272` bytes from `a` and from `b`, `304`
     (the component bound plus the wrapper's 16-byte frame and 16-byte call overhead) from each
     wrapper
   - Tight canonical `CallStack` witness on `a ↔ b` starting from `b`
   - Two-variant-in-same-SCC refusal (`.multipleComponentVariants`) from both entries
   - Distinct nested recursive SCCs (`{main}` calling `{f}`)
   - Unpermitted mutual recursion (`a ↔ b`, both `.forbidden`) from both entries
   - Direct self-recursion (forbidden & bounded), indirect, unresolved, foreign (unmodelled &
     premise-isolated), duplicate function, and unique rule ID `ConcreteSpec.Project.ClauseAccepted@1`
   - Premise collection (`premise_collection_exact`): exactly the reachable foreign-site premises,
     once each, entry's component first, unreachable premises excluded, source premises merged
     without duplicates
   - Dropped premise (`dropped_premise_flips_acceptance`, `dropped_premise_caught_by_completeness`):
     a recursive function with a declared bound and a modelled foreign call reports its premise;
     the same policy route accepts the analyzer's own report with exactly that premise erased, and
     the general theorem
     `checkStackBudget_refuses_unaccepted_premise` refuses the graph for every budget
   - Certificate header (`padded_certificate_refused_by_header`): the producer's certificate
     passes `certHeaderOk` and `certValid`; padded with empty components beyond `|V|` it fails
     `certHeaderOk`, so `certValid` refuses it before any walk (`certValid_eq_false_of_header`)
   - Certificate operands (`shifted_depths_refused_by_operands`, `huge_depths_refused_by_operands`):
     the producer's certificate with every depth shifted by the same amount keeps every depth
     comparison's outcome; it is accepted while depths stay below `|V|` and refused by
     `certOperandsOk` from the first shift reaching `|V|`, including a shift by `2^1000000`
   - Guard placement (`certValid_guard_order`): given the index `buildFnIndex fns` returns,
     `certValid` unfolds (`rfl`) to `certHeaderOk && certOperandsOk && certWalkOk`; moving the
     operand check after the walk keeps every verdict but breaks this equation
   - Mismatched index (`mismatched_index_refused`): the guarded checks run with the index of a
     different function array accept a graph whose direct call is unresolved; `certValid`, which
     builds its own index, refuses it, as does `analyzeCallGraph`
3. Scaling controls (B1):
   - 30-layer diamond chain (62 functions, 120 edges, `2^30` paths) verified by `decide +kernel`
   - 4,000-function graphs (chain, ring SCC, star SCC, 2,000 chained 2-node SCCs, duplicate-at-end)
     and a leaf with 4,000 distinct premises each occurring twice, each checked for its exact
     result, plus a deterministic hash-index bucket-spread check on `buildFnIndex`. These check
     results at scale; they measure no running time. The earlier wall-clock growth control was
     removed (2026-12-10): a timing assertion depends on machine load, and a deterministic step
     count would need a counter threaded through the proof-bearing loops. The cost text in
     `Concrete.Backend.StackBound` is an accounting argument with no executable check.
4. Backend-parametric `FrameSizeSource` controls (F2 & F6b):
   - Synthetic `finalLinkedBinary "llvm"` with distinct `callOverhead` and `foreignCallOverhead`
   - Fail-closed `unavailableFrameSource "llvm"` and `unavailableFrameSource "lcb"`
5. B2 interim Coordinator Ruling controls:
   - `[policy] max-stack-bytes` (`1`, `31`, `32`, `8388608`, absent default) resolves via
     `Driver.Project.resolve` / `Driver.imageStackBytesOf`;
   - `Driver.productionProfile` keeps `maxImageStackBytes = Driver.productionImageStackBytes`
     (`8388608`) on both LCB and LLVM (never instantiated with user `[policy] max-stack-bytes`);
   - `Driver.build` succeeds on both LCB and LLVM (neither backend refuses or accepts a build on
     the basis of LCB's 32-byte `planFrame` body-frame number alone);
   - `Driver.lcbStackFact` and `Driver.llvmStackFact` BOTH report `status = "notEstablished"`,
     `imageBoundBytes = none`, `policyStatus = "notEstablished"`, `accepted = false`, and
     `rule = clauseRule` for every budget (`1`, `31`, `32`, `8388608`), while `lcbStackFact` keeps
     `internalBodyFrameBytes = some 32` separate without comparing against budget;
   - `Concrete.Premises.stackBudgetStatus ∈ Concrete.Premises.trustedBaseLines`.
-/

namespace ConcreteChecks.StageInterfaces.Backend.StackBound

open Concrete Concrete.Contracts Concrete.Interfaces
open Concrete.Backend.LCBJob (lcbFunctionJob)
open Concrete.Backend.StackBound
open ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan ConcreteSpec.Project
open ConcreteSpec.StageInterface ConcreteSpec.StageGrammar
open LeanCompilerBackend.Verified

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

/-! ## 1. Registered Slice 0 Internal Body-Frame Controls: `fn main() -> u8 { return 20 + 22; }` (32 B / 64 B) -/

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
  exact ConcreteChecks.except_ok_of_isSome (addCompiledFast_ok route)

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

theorem add_checked_body_frame_bound :
    analyzeSlice0BodyFrame slice0EntryId (Slice0EndToEnd.output .checked).body =
      .ok ⟨slice0EntryId, 32, []⟩ := by
  rw [analyzeSlice0BodyFrame_eq, add_checked_frameBytes]

theorem add_unchecked_body_frame_bound :
    analyzeSlice0BodyFrame slice0EntryId (Slice0EndToEnd.output .unchecked).body =
      .ok ⟨slice0EntryId, 64, []⟩ := by
  rw [analyzeSlice0BodyFrame_eq, add_unchecked_frameBytes]

/-- Internal body-frame machine soundness instantiated on the exact registered `.checked` output
and LCB artifact (body frame bytes only; not a `[policy] max-stack-bytes` acceptance). -/
theorem add_checked_body_frame_sound :
    Slice0BodyFrameSoundness slice0EntryId (Slice0EndToEnd.output .checked).body
      (addArtifact .checked) ⟨slice0EntryId, 32, []⟩ :=
  lcbInput_body_frame_sound_lcb_machine (addCompiled .checked) add_checked_body_frame_bound

/-- Body-frame tightness witness (1 byte below 32 B, `.checked`): both MIR and assembly exceed
31 bytes of body frame depth in 1 step from every valid entry state. -/
theorem add_checked_body_frame_tight_witness :
    (∀ args s, Machine.EntryState (addArtifact .checked).code.stackMIR.parameters args
        (addArtifact .checked).code.stackMIR.layout.frameBytes false s →
      ∃ t, Machine.Step (Machine.stepMIR (addArtifact .checked).code.stackMIR) s t ∧
        31 < stackDepth t.data) ∧
    (∀ args s, Machine.EntryState (addArtifact .checked).code.assembly.parameters args
        (addArtifact .checked).code.assembly.frameBytes true s →
      ∃ t, Machine.Step (Machine.stepAssembly (addArtifact .checked).code.assembly) s t ∧
        31 < stackDepth t.data) :=
  slice0_body_frame_exceeds_witness (addCompiled .checked)
    (by rw [add_checked_frameBytes]; omega)

/-- Internal body-frame machine soundness instantiated on the exact registered `.unchecked` output. -/
theorem add_unchecked_body_frame_sound :
    Slice0BodyFrameSoundness slice0EntryId (Slice0EndToEnd.output .unchecked).body
      (addArtifact .unchecked) ⟨slice0EntryId, 64, []⟩ :=
  lcbInput_body_frame_sound_lcb_machine (addCompiled .unchecked) add_unchecked_body_frame_bound

/-- Body-frame tightness witness (1 byte below 64 B, `.unchecked`): both MIR and assembly exceed
63 bytes (and 32 bytes) of body frame depth in 1 step. -/
theorem add_unchecked_body_frame_tight_witness :
    (∀ args s, Machine.EntryState (addArtifact .unchecked).code.stackMIR.parameters args
        (addArtifact .unchecked).code.stackMIR.layout.frameBytes false s →
      ∃ t, Machine.Step (Machine.stepMIR (addArtifact .unchecked).code.stackMIR) s t ∧
        63 < stackDepth t.data) ∧
    (∀ args s, Machine.EntryState (addArtifact .unchecked).code.assembly.parameters args
        (addArtifact .unchecked).code.assembly.frameBytes true s →
      ∃ t, Machine.Step (Machine.stepAssembly (addArtifact .unchecked).code.assembly) s t ∧
        63 < stackDepth t.data) :=
  slice0_body_frame_exceeds_witness (addCompiled .unchecked)
    (by rw [add_unchecked_frameBytes]; omega)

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
  ConcreteChecks.except_ok_of_isSome (constCompiled_ok route)

set_option maxRecDepth 8192 in
theorem const_frameBytes (route : Route) :
    (planFrame (constOutput route).body).frameBytes = 0 := by
  cases route <;> decide +kernel

theorem const_zero_body_frame_bound (route : Route) :
    analyzeSlice0BodyFrame slice0EntryId (constOutput route).body = .ok ⟨slice0EntryId, 0, []⟩ := by
  rw [analyzeSlice0BodyFrame_eq, const_frameBytes route]

/-- Zero-frame exactness control: `return 42;` compiles to a 0-byte body frame on both routes
and satisfies `Slice0BodyFrameSoundness`. -/
theorem const_zero_body_frame_sound (route : Route) :
    Slice0BodyFrameSoundness slice0EntryId (constOutput route).body (constArtifact route)
      ⟨slice0EntryId, 0, []⟩ :=
  lcbInput_body_frame_sound_lcb_machine (constCompiled route) (const_zero_body_frame_bound route)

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
  ConcreteChecks.except_ok_of_isSome (letCompiled_ok route)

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

theorem let_unchecked_body_frame_bound :
    analyzeSlice0BodyFrame slice0EntryId (letOutput .unchecked).body =
      .ok ⟨slice0EntryId, 192, []⟩ := by
  rw [analyzeSlice0BodyFrame_eq, let_unchecked_has_phi_staging.2]

theorem let_unchecked_body_frame_sound :
    Slice0BodyFrameSoundness slice0EntryId (letOutput .unchecked).body (letArtifact .unchecked)
      ⟨slice0EntryId, 192, []⟩ :=
  lcbInput_body_frame_sound_lcb_machine (letCompiled .unchecked) let_unchecked_body_frame_bound

theorem let_unchecked_body_frame_tight_witness :
    ∀ args s, Machine.EntryState (letArtifact .unchecked).code.assembly.parameters args
        (letArtifact .unchecked).code.assembly.frameBytes true s →
      ∃ t, Machine.Step (Machine.stepAssembly (letArtifact .unchecked).code.assembly) s t ∧
        191 < stackDepth t.data :=
  (slice0_body_frame_exceeds_witness (letCompiled .unchecked)
    (by rw [let_unchecked_has_phi_staging.2]; omega)).2

theorem let_checked_body_frame_bound :
    analyzeSlice0BodyFrame slice0EntryId (letOutput .checked).body =
      .ok ⟨slice0EntryId, 64, []⟩ := by
  rw [analyzeSlice0BodyFrame_eq, let_checked_frameBytes]

theorem let_checked_body_frame_sound :
    Slice0BodyFrameSoundness slice0EntryId (letOutput .checked).body (letArtifact .checked)
      ⟨slice0EntryId, 64, []⟩ :=
  lcbInput_body_frame_sound_lcb_machine (letCompiled .checked) let_checked_body_frame_bound

/-- Body-frame tightness witness (1 byte below 64 B on `let .checked`): both MIR and assembly
exceed 63 bytes of body frame depth in 1 step. -/
theorem let_checked_body_frame_tight_witness :
    (∀ args s, Machine.EntryState (letArtifact .checked).code.stackMIR.parameters args
        (letArtifact .checked).code.stackMIR.layout.frameBytes false s →
      ∃ t, Machine.Step (Machine.stepMIR (letArtifact .checked).code.stackMIR) s t ∧
        63 < stackDepth t.data) ∧
    (∀ args s, Machine.EntryState (letArtifact .checked).code.assembly.parameters args
        (letArtifact .checked).code.assembly.frameBytes true s →
      ∃ t, Machine.Step (Machine.stepAssembly (letArtifact .checked).code.assembly) s t ∧
        63 < stackDepth t.data) :=
  slice0_body_frame_exceeds_witness (letCompiled .checked)
    (by rw [let_checked_frameBytes]; omega)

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
Entering at `a` or `b` gives `272`; each wrapper (`wrap [a, b]`, `wrap [b, a]`, `wrap [a]`,
`wrap [b]`: frame `16`, call overhead `16`) gives `16 + 16 + 272 = 304`, whichever member it calls
and in whichever order. -/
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

/-- Concrete dynamic `CallStack` entering `a ↔ b` at `b` (`b → a → b → a`, 3 in-SCC edges =
`48+16 + 32+16 + 48+16 + 32 = 208 ≤ 272`) instantiating `checkStackBudget_callStack_sound` with
canonical `SameSCC` `RespectsRecursion`. -/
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
`ConcreteSpec.Project.ClauseAccepted@1` (`clauseRule`). -/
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
      (some (.unboundedRecursion [fnMain]))).ruleId = clauseRule ∧
    validateRule clauseRule = some registeredStackPolicyRule ∧
    ¬ ClauseAccepted (⟨.maxStackBytes 4096, []⟩,
        stackOnlyFacts fnMain (analyzeCallGraph forbiddenSelfRecGraph fnMain)) := by
  refine ⟨rfl, validateRule_stackPolicyRule, ?_⟩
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
  decide +kernel

/-- Premise collection: the report carries exactly the premises of the modelled foreign call sites
on functions reachable from `entry`, once each, in first-occurrence order over the certified
components from the entry's component to the sinks (`main` first, `h` last). `p1` occurs three
times and `p2`, `p3` twice on reachable sites; `p4` sits only on the unreachable `z` and must not
appear. `analyzeWithSource` then merges the source's premises (`p3` again, new `p5`) without
duplicates. -/
private def premAt (key : String) : PremiseId :=
  ⟨.foreignFunction, .package slice0EntryId.module.package ⟨⟨key⟩⟩⟩

private def premiseDiamondGraph : CallGraph :=
  let fx (key : String) : CallSite := .foreign "ext" 0 (some (8, premAt key))
  { functions :=
      [ { id := fnMain, frameBytes := 32, recursion := .forbidden,
          calls := [.direct fnA 0, .direct fnB 0, fx "p1", fx "p1"] }
      , { id := fnA, frameBytes := 16, recursion := .forbidden, calls := [.direct fnH 0, fx "p2"] }
      , { id := fnB, frameBytes := 16, recursion := .forbidden,
          calls := [.direct fnH 0, fx "p2", fx "p3"] }
      , { id := fnH, frameBytes := 16, recursion := .forbidden, calls := [fx "p3", fx "p1"] }
      , { id := fnId "z", frameBytes := 16, recursion := .forbidden, calls := [fx "p4"] } ] }

private def premiseSource : FrameSizeSource Nat where
  kind := .finalLinkedBinary "llvm"
  frameBytes := fun n => some n
  callOverhead := fun _ _ => 0
  foreignCallOverhead := fun _ _ => 0
  sourcePremises := [premAt "p3", premAt "p5", premAt "p3"]

private def premiseDiamondSkeleton : CallGraphSkeleton Nat :=
  { functions := premiseDiamondGraph.functions.map fun fn =>
      { id := fn.id, payload := fn.frameBytes, recursion := fn.recursion,
        calls := fn.calls.map fun
          | .direct callee _ => .direct callee
          | .indirect => .indirect
          | .foreign sym _ bound => .foreign sym bound } }

theorem premise_collection_exact :
    analyzeCallGraph premiseDiamondGraph fnMain =
      .ok ⟨fnMain, 72, [premAt "p1", premAt "p2", premAt "p3"]⟩ ∧
    analyzeWithSource premiseSource premiseDiamondSkeleton fnMain =
      .ok ⟨fnMain, 72, [premAt "p1", premAt "p2", premAt "p3", premAt "p5"]⟩ := by
  decide +kernel

/-- `certValid` refuses a certificate with more components than functions in its
header check, before any walk. The certificate comes from the producer (`buildCondensation` on
`premiseDiamondGraph`); the producer's certificate passes both the header and full validation,
and the same certificate padded with empty components (and a matching `isCyclic`, so every array
size still agrees) fails exactly the `comps.size ≤ |V|` header conjunct. -/
private def paddedCertVerdicts (g : CallGraph) (entry : FnId) (pad : Nat) :
    Option (Bool × Bool × Bool × Bool) :=
  let fns := g.functions.toArray
  match buildFnIndex fns with
  | .error _ => none
  | .ok idx =>
    match idx.lookup entry with
    | none => none
    | some entryIdx =>
      match buildCondensation fns idx entryIdx with
      | .error _ => none
      | .ok cert =>
        let padded := { cert with
          comps := cert.comps ++ Array.replicate pad []
          isCyclic := cert.isCyclic ++ Array.replicate pad false }
        some (certHeaderOk fns entry cert, certValid fns entry cert,
          certHeaderOk fns entry padded, certValid fns entry padded)

theorem padded_certificate_refused_by_header :
    paddedCertVerdicts premiseDiamondGraph fnMain 2 = some (true, true, false, false) := by
  decide +kernel

/-- `certValid` refuses certificate depths `≥ |V|` in `certOperandsOk`, before any walk. The
certificate comes from the producer (`buildCondensation` on `mutualOrderGraph` from `wrap_ab`,
7 functions, one 2-node component whose spanning-tree depths are compared). Adding the same
`shift` to every `fwdDepth` and `bwdDepth` entry keeps every depth comparison's outcome, so only
the operand bound can refuse the shifted certificate: the verdicts are (producer certificate
accepted, shifted header ok, shifted operands ok, shifted certificate accepted). The producer's
depths are at most `1`, so `shift = 5` keeps every depth below `|V| = 7` and is accepted, and
`shift = 6` is the smallest shift that reaches `|V|`; `2^1000000` is the review's operand. -/
private def shiftedCertVerdicts (g : CallGraph) (entry : FnId) (shift : Nat) :
    Option (Bool × Bool × Bool × Bool) :=
  let fns := g.functions.toArray
  match buildFnIndex fns with
  | .error _ => none
  | .ok idx =>
    match idx.lookup entry with
    | none => none
    | some entryIdx =>
      match buildCondensation fns idx entryIdx with
      | .error _ => none
      | .ok cert =>
        let shifted := { cert with
          fwdDepth := cert.fwdDepth.map (· + shift)
          bwdDepth := cert.bwdDepth.map (· + shift) }
        some (certValid fns entry cert, certHeaderOk fns entry shifted,
          certOperandsOk fns shifted, certValid fns entry shifted)

theorem shifted_depths_refused_by_operands :
    shiftedCertVerdicts mutualOrderGraph fnWrapAB 5 = some (true, true, true, true) ∧
    shiftedCertVerdicts mutualOrderGraph fnWrapAB 6 = some (true, true, false, false) := by
  decide +kernel

theorem huge_depths_refused_by_operands :
    shiftedCertVerdicts mutualOrderGraph fnWrapAB (2 ^ 1000000) = some (true, true, false, false) := by
  decide +kernel

/-- Mismatched-index control (the round-7 review's reproducer). `boundPair` is `main → b` with `b`
defined; `strayPair` has the same shape and identifiers except that its second function is `a`,
so `main`'s direct call to `b` is unresolved there. The certificate is the producer's
(`buildCondensation`) for `boundPair`, and `boundIdx` is `buildFnIndex` of `boundPair`: an index
built for a different function array. The verdicts are (the guarded checks of `certValid` run on
`strayPair` with `boundIdx`, `certValid` on `boundPair`, `certValid` on `strayPair`). The first is
`true`: a validator that took its index from the caller would accept `strayPair` with an
unresolved direct call. `certValid` takes no index and builds `strayPair`'s own, so it refuses;
`certValid_direct_callees_resolved` proves the same for every input. -/
private def boundPair : CallGraph :=
  { functions :=
      [ { id := fnMain, frameBytes := 16, recursion := .forbidden, calls := [.direct fnB 0] }
      , { id := fnB, frameBytes := 16, recursion := .forbidden, calls := [] } ] }

private def strayPair : CallGraph :=
  { functions :=
      [ { id := fnMain, frameBytes := 16, recursion := .forbidden, calls := [.direct fnB 0] }
      , { id := fnA, frameBytes := 16, recursion := .forbidden, calls := [] } ] }

private def mismatchedIndexVerdicts : Option (Bool × Bool × Bool) :=
  let boundFns := boundPair.functions.toArray
  let strayFns := strayPair.functions.toArray
  match buildFnIndex boundFns with
  | .error _ => none
  | .ok boundIdx =>
    match boundIdx.lookup fnMain with
    | none => none
    | some entryIdx =>
      match buildCondensation boundFns boundIdx entryIdx with
      | .error _ => none
      | .ok cert =>
        some (certHeaderOk strayFns fnMain cert && certOperandsOk strayFns cert &&
            certWalkOk strayFns boundIdx cert,
          certValid boundFns fnMain cert, certValid strayFns fnMain cert)

theorem mismatched_index_refused :
    mismatchedIndexVerdicts = some (true, true, false) ∧
    analyzeCallGraph strayPair fnMain = .error (.unresolvedCallee (some fnMain) fnB) := by
  decide +kernel

/-- Guard placement: given the index `buildFnIndex fns` returns, `certValid` is the short-circuit
conjunction of `certHeaderOk`, then `certOperandsOk`, then `certWalkOk`, so the walk is not
evaluated unless both checks accept. Proved by unfolding alone (`rfl`): moving
`certOperandsOk` after `certWalkOk` keeps every verdict (the conjunction is commutative) but
breaks this definitional equation. `analyzeCallGraph` runs the same guarded checks
(`certValidAt`). -/
theorem certValid_guard_order {fns : Array FunctionSummary} {entry : FnId}
    {cert : CondensationCert} {fnIdx : FnIndex} (h : buildFnIndex fns = .ok fnIdx) :
    certValid fns entry cert =
      (certHeaderOk fns entry cert && certOperandsOk fns cert && certWalkOk fns fnIdx cert) := by
  unfold certValid
  rw [h]
  rfl

/-- Dropped-premise control (the review's round-5 mutation): `r` declares the component's bound
(`.bounded 2`), calls itself, and makes one modelled foreign call carrying `premAt "pr"`.
`compBound({r}) = 2 * 16 + (16 + 8) = 56`, so `main` (16 B) has bound `72`. The analysis reports
the premise; the policy accepts at `72` only when `premAt "pr"` is acceptable, and refuses with
`.unacceptedAssumption` otherwise. The last conjunct takes the analyzer's own report, erases exactly
that one premise (`List.erase`), and runs the same policy route (`checkAnalysisBudget`) on it: it
accepts, so an analyzer that dropped the premise flips the verdict, and this theorem and
`dropped_premise_caught_by_completeness` fail to elaborate. -/
private def recForeignMain : FunctionSummary :=
  { id := fnMain, frameBytes := 16, recursion := .forbidden, calls := [.direct (fnId "r") 0] }

private def recForeignR : FunctionSummary :=
  { id := fnId "r", frameBytes := 16, recursion := .bounded 2,
    calls := [.direct (fnId "r") 0, .foreign "ext" 0 (some (8, premAt "pr"))] }

private def recForeignGraph : CallGraph := { functions := [recForeignMain, recForeignR] }

theorem dropped_premise_flips_acceptance :
    analyzeCallGraph recForeignGraph fnMain = .ok ⟨fnMain, 72, [premAt "pr"]⟩ ∧
    checkStackBudget recForeignGraph fnMain 72 [premAt "pr"] =
      .ok ⟨fnMain, 72, 72, [premAt "pr"]⟩ ∧
    checkStackBudget recForeignGraph fnMain 72 [] =
      .error ⟨⟨fnMain, .maxStackBytes 72, .function, .unacceptedAssumption (premAt "pr")⟩,
        some 72, none⟩ ∧
    checkAnalysisBudget fnMain 72 []
        ((analyzeCallGraph recForeignGraph fnMain).map fun r =>
          { r with premises := r.premises.erase (premAt "pr") }) = .ok ⟨fnMain, 72, 72, []⟩ := by
  decide +kernel

/-- The same refusal derived from the general theorem `checkStackBudget_refuses_unaccepted_premise`
(premise completeness consumed by the policy), for every budget: `r` is reachable from `main`
and carries `premAt "pr"`. -/
theorem dropped_premise_caught_by_completeness (budget : Nat) :
    (checkStackBudget recForeignGraph fnMain budget []).isOk = false :=
  checkStackBudget_refuses_unaccepted_premise (p := premAt "pr")
    ⟨fnId "r", recForeignR, "ext", 0, 8,
      .step ⟨recForeignMain, 0, by decide, List.Mem.head _⟩ (.refl _), by decide, by decide⟩
    (by simp)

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

/-! ## 5. B1 Results at Scale (Diamond Chain + 4,000-Function Graphs; No Timing) -/

/-- Build an `N`-layer diamond chain: `root (16)` → `(L_0, R_0)` → ... → `(L_{N-1}, R_{N-1})`
→ `sink (16)` with `2 * N + 2` nodes and, for `N ≥ 1`, `4 * N` edges and `2^N` distinct call paths.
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
/-- Exponential-path DAG control: 30-layer diamond chain (62 functions, 120 edges,
`2^30 > 1.07 billion` paths) computes the exact bound `48 * 30 + 48 = 1488` bytes. -/
theorem f5_diamond_chain_30_fast :
    analyzeCallGraph (diamondChain 30) fnMain = .ok ⟨fnMain, 1488, []⟩ ∧
    checkStackBudget (diamondChain 30) fnMain 1488 [] = .ok ⟨fnMain, 1488, 1488, []⟩ ∧
    checkStackBudget (diamondChain 30) fnMain 1487 [] =
      .error ⟨⟨fnMain, .maxStackBytes 1487, .function, .contradicted⟩, some 1488, none⟩ := by
  decide +kernel

/-- Linear call chain of `n` functions (`c_0 → c_1 → ... → c_{n-1}`), each 16 B, 0 overhead.
Exact bound = `16 * n`. -/
private def chainGraph (n : Nat) : CallGraph :=
  let fns := (List.range n).map fun i =>
    { id := fnId s!"c_{i}", frameBytes := 16, recursion := .forbidden,
      calls := if i + 1 < n then [.direct (fnId s!"c_{i + 1}") 0] else [] }
  { functions := fns }

/-- Single `n`-node cyclic ring SCC (`r_0 → r_1 → ... → r_{n-1} → r_0`) with `.bounded 5` on
`r_0`, each 16 B, 0 overhead. Exact bound = `5 * 16 + 16 = 96`. -/
private def ringGraph (n : Nat) : CallGraph :=
  let fns := (List.range n).map fun i =>
    { id := fnId s!"r_{i}", frameBytes := 16,
      recursion := if i == 0 then .bounded 5 else .forbidden,
      calls := [.direct (fnId s!"r_{(i + 1) % n}") 0] }
  { functions := fns }

/-- Single `n`-node star SCC: hub `s_0` (`.bounded 3`) calls all spokes `s_1..s_{n-1}`, and each
spoke calls `s_0`; each 16 B, 0 overhead. Exact bound = `3 * 16 + 16 = 64`. -/
private def starSCCGraph (n : Nat) : CallGraph :=
  let hubCalls := (List.range (n - 1)).map fun j => .direct (fnId s!"s_{j + 1}") 0
  let hub : FunctionSummary :=
    { id := fnId "s_0", frameBytes := 16, recursion := .bounded 3, calls := hubCalls }
  let spokes := (List.range (n - 1)).map fun j =>
    { id := fnId s!"s_{j + 1}", frameBytes := 16, recursion := .forbidden,
      calls := [.direct (fnId "s_0") 0] }
  { functions := hub :: spokes }

/-- `pairs` chained 2-node cyclic SCCs (`2 * pairs` functions total): each pair `(pa_i, pb_i)` has
`pa_i` (`.bounded 1`, 8 B, calls `pb_i` with overhead 8) and `pb_i` (`.forbidden`, 8 B, calls
`pa_i` with overhead 8 and `pa_{i+1}` with overhead 8 if `i + 1 < pairs`).
Exact bound for `pairs ≥ 1` is `32 * pairs - 8`. -/
private def disjointPairsGraph (pairs : Nat) : CallGraph :=
  let fns := (List.range pairs).flatMap fun i =>
    let a := fnId s!"pa_{i}"
    let b := fnId s!"pb_{i}"
    let next := if i + 1 < pairs then [.direct (fnId s!"pa_{i + 1}") 8] else []
    [ { id := a, frameBytes := 8, recursion := .bounded 1, calls := [.direct b 8] }
    , { id := b, frameBytes := 8, recursion := .forbidden, calls := .direct a 8 :: next } ]
  { functions := fns }

/-- Premise-heavy graph: `pf_main` (16 B) calls `pf_leaf` (16 B) with overhead 0, and `pf_leaf` makes
`n` modelled foreign calls (overhead 0, 8 B) carrying `n` distinct premises, followed by the same
`n` premises again. Exact bound `16 + 16 + 8 = 40`; exact premise list `pf_0, ..., pf_{n-1}`.
Checks the exact deduplicated premise list at `n = 4000`. -/
private def premiseFanGraph (n : Nat) : CallGraph :=
  let sites := (List.range n).map fun i => CallSite.foreign "ext" 0 (some (8, premAt s!"pf_{i}"))
  { functions :=
      [ { id := fnId "pf_main", frameBytes := 16, recursion := .forbidden,
          calls := [.direct (fnId "pf_leaf") 0] }
      , { id := fnId "pf_leaf", frameBytes := 16, recursion := .forbidden, calls := sites ++ sites } ] }

private def premiseFanExpected (n : Nat) : Except StackBoundError StackBoundReport :=
  .ok ⟨fnId "pf_main", 40, (List.range n).map fun i => premAt s!"pf_{i}"⟩

/-- `n` distinct functions followed by a duplicate of `c_0` at the end. -/
private def dupAtEndGraph (n : Nat) : CallGraph :=
  let base := (chainGraph n).functions
  { functions := base ++ [{ id := fnId "c_0", frameBytes := 16, recursion := .forbidden, calls := [] }] }

-- B1 large-graph control (4,000 functions across all four topologies + duplicate-at-end +
-- 4,000 premises on one leaf + deterministic hash-index bucket distribution check). Results only.
open Lean Elab Command in
run_cmd liftCoreM do
  let n := 4000
  let chain := chainGraph n
  -- Deterministic hash-index verification on 4,000 functions: power-of-2 table >= 2*n,
  -- total entries = n, and bounded max bucket chain (catches regression to a single bucket / list).
  match buildFnIndex chain.functions.toArray with
  | .error dup => throwError s!"B1 control: unexpected duplicate in chainGraph {n}: {dup.name.text}"
  | .ok idx =>
    let mut total := 0
    let mut maxBucket := 0
    for bk in idx.buckets do
      total := total + bk.length
      if bk.length > maxBucket then maxBucket := bk.length
    unless idx.buckets.size == 8192 && total == n && maxBucket ≤ 12 do
      throwError s!"B1 control: bad FnIndex spread (buckets={idx.buckets.size}, total={total}, maxBucket={maxBucket})"
  unless analyzeCallGraph chain (fnId "c_0") == .ok ⟨fnId "c_0", 16 * n, []⟩ do
    throwError s!"B1 control: chainGraph {n} returned wrong bound"
  unless analyzeCallGraph (ringGraph n) (fnId "r_0") == .ok ⟨fnId "r_0", 96, []⟩ do
    throwError s!"B1 control: ringGraph {n} returned wrong bound"
  unless analyzeCallGraph (starSCCGraph n) (fnId "s_0") == .ok ⟨fnId "s_0", 64, []⟩ do
    throwError s!"B1 control: starSCCGraph {n} returned wrong bound"
  let pairs := 2000
  unless analyzeCallGraph (disjointPairsGraph pairs) (fnId "pa_0") ==
      .ok ⟨fnId "pa_0", 32 * pairs - 8, []⟩ do
    throwError s!"B1 control: disjointPairsGraph {pairs} returned wrong bound"
  unless analyzeCallGraph (dupAtEndGraph n) (fnId "c_0") == .error (.duplicateFunction (fnId "c_0")) do
    throwError s!"B1 control: dupAtEndGraph {n} did not refuse duplicate"
  unless analyzeCallGraph (premiseFanGraph n) (fnId "pf_main") == premiseFanExpected n do
    throwError s!"B1 control: premiseFanGraph {n} returned wrong report"

/-! ## 6. F2 & F6b Backend-Parametric `FrameSizeSource` Controls -/

private def twoFnSkeleton : CallGraphSkeleton Nat :=
  { functions :=
      [ { id := fnMain, payload := 48, recursion := .forbidden, calls := [.direct fnH] }
      , { id := fnH, payload := 64, recursion := .forbidden, calls := [] } ] }

private def foreignOverheadSkeleton : CallGraphSkeleton Nat :=
  { functions :=
      [ { id := fnMain, payload := 32, recursion := .forbidden,
          calls := [.foreign "concrete_rt_write_all" (some (128, premForeign))] } ] }

private def mockLinkedLLVMFrameSource : FrameSizeSource Nat where
  kind := .finalLinkedBinary "llvm"
  frameBytes := fun n => some n
  callOverhead := fun _ _ => 16
  foreignCallOverhead := fun _ sym => if sym == "concrete_rt_write_all" then 24 else 8
  sourcePremises := []

/-- Backend-parametric analyzer accepts a linked-binary `FrameSizeSource` (exact 128 B direct
bound), applies `foreignCallOverhead` (24 B, distinct from `callOverhead` 16 B, giving
`32 + 24 + 128 = 184` B on `.foreign`, isolating F6b), and fails closed with `.missingFrameSize`
on BOTH `unavailableFrameSource "llvm"` and `unavailableFrameSource "lcb"`. -/
theorem f2_backend_parametric_sources :
    checkBudgetWithSource mockLinkedLLVMFrameSource twoFnSkeleton fnMain 128 [] =
      .ok ⟨fnMain, 128, 128, []⟩ ∧
    checkBudgetWithSource mockLinkedLLVMFrameSource twoFnSkeleton fnMain 127 [] =
      .error ⟨⟨fnMain, .maxStackBytes 127, .function, .contradicted⟩, some 128, none⟩ ∧
    checkBudgetWithSource mockLinkedLLVMFrameSource foreignOverheadSkeleton fnMain 184 [premForeign] =
      .ok ⟨fnMain, 184, 184, [premForeign]⟩ ∧
    checkBudgetWithSource mockLinkedLLVMFrameSource foreignOverheadSkeleton fnMain 183 [premForeign] =
      .error ⟨⟨fnMain, .maxStackBytes 183, .function, .contradicted⟩, some 184, none⟩ ∧
    checkBudgetWithSource (unavailableFrameSource "llvm") twoFnSkeleton fnMain 4096 [] =
      .error ⟨⟨fnMain, .maxStackBytes 4096, .function, .unknown⟩, none,
        some (.missingFrameSize fnMain)⟩ ∧
    checkBudgetWithSource (unavailableFrameSource "lcb") twoFnSkeleton fnMain 4096 [] =
      .error ⟨⟨fnMain, .maxStackBytes 4096, .function, .unknown⟩, none,
        some (.missingFrameSize fnMain)⟩ := by
  decide +kernel

/-! ## 7. B2 Interim Coordinator Ruling Controls (`notEstablished` on Both Backends, `P_image_stack` Fixed at 8 MiB) -/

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

end CallGraphControls

end ConcreteChecks.StageInterfaces.Backend.StackBound
