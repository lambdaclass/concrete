import Concrete.Backend.StackBound
import Concrete.Refusal
import ConcreteSpec.StageInterface
import Concrete.Interfaces.Carriers
import LeanCompilerBackend.Verified.Plans

/-!
# Runtime Slice 0 Stack-Bound Check and Driver Enforcement

Defines the Slice 0 `lcbPlanFrameSource : FrameSizeSource Source.Function` (backed by LCB's
verified frame planner `LeanCompilerBackend.Verified.planFrame`), the Slice 0 call-graph skeleton
and budget checks (`analyzeSlice0`, `checkSlice0Budget`, `checkLCBInputBudget`), and the
driver-facing pre-publication enforcer (`enforceLCBInputBudget`) citing
`ConcreteSpec.Project.MaxStackBytesAccepted@1`.

Separated from `Concrete.Backend.StackBound.Slice0` so the development and installed CLIs
(`Main`, `nix/PackageMain`) link only the runtime check without pulling in proof-only LCB
abstract-machine modules (`LeanCompilerBackend.Verified.Machine`).
-/

namespace Concrete.Backend.StackBound

open ConcreteSpec.Core (FnId PremiseId)
open Concrete.Interfaces (Profile LCBInput)
open LeanCompilerBackend.Verified

/-- Canonical entry function identity for Slice 0 (`ConcreteSpec.StageInterface.earlyEntry`). -/
abbrev slice0EntryId : FnId := ConcreteSpec.StageInterface.earlyEntry

/-- Per-function stack frame size directly from LCB's own frame layout (`planFrame`),
never from BIR slot counts (ROADMAP R-0581). -/
def lcbFrameBytes (f : Source.Function) : Nat := (planFrame f).frameBytes

/-- Backend-parametric `FrameSizeSource` backed by LCB's verified pre-emission frame planner
`LeanCompilerBackend.Verified.planFrame` (covering `concrete_body` on LCB; whole-image linked
binary decoding on both LLVM and LCB is deferred to R-0754). -/
def lcbPlanFrameSource : FrameSizeSource Source.Function where
  kind := .lcbPlanFrame
  frameBytes := fun f => some (planFrame f).frameBytes
  callOverhead := fun _ _ => 0
  sourcePremises := []

/-- Build the Slice 0 single-function call-graph skeleton for an LCB `Source.Function`. -/
def slice0Skeleton (entry : FnId) (f : Source.Function) : CallGraphSkeleton Source.Function :=
  { functions := [{ id := entry, payload := f, recursion := .forbidden, calls := [] }] }

/-- Build the Slice 0 single-function leaf call graph for an LCB `Source.Function`. -/
def slice0CallGraph (entry : FnId) (f : Source.Function) : CallGraph :=
  { functions := [{ id := entry, frameBytes := lcbFrameBytes f, recursion := .forbidden, calls := [] }] }

/-- Build the Slice 0 leaf call graph directly from a registered `LCBInput` handoff. -/
def lcbInputCallGraph {profile : Profile} (entry : FnId) (output : LCBInput profile) : CallGraph :=
  slice0CallGraph entry output.body

theorem instantiateCallGraph_slice0 (entry : FnId) (f : Source.Function) :
    instantiateCallGraph lcbPlanFrameSource (slice0Skeleton entry f) =
      .ok (slice0CallGraph entry f) := by
  simp [instantiateCallGraph, lcbPlanFrameSource, slice0Skeleton, slice0CallGraph, lcbFrameBytes]
  rfl

/-- Compute the Slice 0 stack bound through the backend-parametric `analyzeWithSource` engine
instantiated with `lcbPlanFrameSource`. -/
def analyzeSlice0 (entry : FnId) (f : Source.Function) :
    Except StackBoundError StackBoundReport :=
  analyzeWithSource lcbPlanFrameSource (slice0Skeleton entry f) entry

/-- Check a Slice 0 LCB body against `maxStackBytes` through `checkBudgetWithSource`
(`lcbPlanFrameSource`, zero extra premises required for the verified LCB body). -/
def checkSlice0Budget (entry : FnId) (f : Source.Function) (maxStackBytes : Nat) :
    Except StackBudgetRefusal StackBudgetCertificate :=
  checkBudgetWithSource lcbPlanFrameSource (slice0Skeleton entry f) entry maxStackBytes []

/-- Check a registered `LCBInput` handoff against `maxStackBytes` (defaulting to
`profile.maxImageStackBytes`). -/
def checkLCBInputBudget {profile : Profile} (entry : FnId) (output : LCBInput profile)
    (maxStackBytes : Nat := profile.maxImageStackBytes) :
    Except StackBudgetRefusal StackBudgetCertificate :=
  checkSlice0Budget entry output.body maxStackBytes

/-- Human-readable detail for a `StackBoundError` when rendering policy refusals or `facts`. -/
def renderStackBoundError : StackBoundError → String
  | .duplicateFunction fn => s!"duplicate function `{fn.name.text}` in call graph"
  | .unresolvedCallee none callee => s!"unresolved entry function `{callee.name.text}`"
  | .unresolvedCallee (some caller) callee =>
    s!"unresolved direct callee `{callee.name.text}` from `{caller.name.text}`"
  | .indirectCall caller => s!"indirect call in `{caller.name.text}` has no static callee set"
  | .foreignCall caller sym => s!"foreign call `{sym}` from `{caller.name.text}` has no declared stack bound"
  | .missingFrameSize fn => s!"frame size unavailable for `{fn.name.text}`"
  | .unboundedRecursion comp =>
    let names := ", ".intercalate (comp.map fun f => f.name.text)
    s!"recursive call-graph component [{names}] has no declared variant measure (OD82)"
  | .multipleComponentVariants fns =>
    let names := ", ".intercalate (fns.map fun f => f.name.text)
    s!"recursive call-graph component declares multiple variant measures [{names}] (OD82 allows one)"
  | .invalidCondensation entry => s!"call-graph condensation certificate invalid at `{entry.name.text}`"

private def renderPremiseId (prem : PremiseId) : String :=
  let kind := match prem.kind with
    | .target => "target"
    | .heap => "heap"
    | .stack => "stack"
    | .foreignFunction => "foreign"
    | .trustedSurface => "trusted-surface"
    | .entropy => "entropy"
    | .assume => "assume"
  match prem.scope with
  | .package pkg rel => s!"{kind}:{pkg.name.text}.{rel.token.text}"
  | .function _ => s!"{kind}:function"

/-- Driver-facing pre-publication enforcement for a registered `LCBInput` handoff against the
configured `[policy] max-stack-bytes` limit, refusing with `Concrete.Refusal.stackBudget`
(`POLICY`, exit `1`, citing `ConcreteSpec.Project.MaxStackBytesAccepted@1`). -/
def enforceLCBInputBudget {profile : Profile} (output : LCBInput profile)
    (maxStackBytes : Nat := profile.maxImageStackBytes) :
    Except Concrete.Refusal StackBudgetCertificate :=
  match checkLCBInputBudget slice0EntryId output maxStackBytes with
  | .ok cert => .ok cert
  | .error refusal =>
    let detail := match refusal.analysisError with
      | some err => renderStackBoundError err
      | none =>
        match refusal.policy.violation with
        | .contradicted => "LCB concrete_body planFrame bound"
        | .unknown => "stack bound unknown"
        | .unacceptedAssumption prem => s!"unaccepted assumption `{renderPremiseId prem}`"
    .error (.stackBudget "LCB" refusal.boundBytes maxStackBytes detail)

/-- On a Slice 0 leaf function, `analyzeSlice0` reduces exactly to `(planFrame f).frameBytes`
with no premises. -/
theorem analyzeSlice0_eq (entry : FnId) (f : Source.Function) :
    analyzeSlice0 entry f = .ok ⟨entry, (planFrame f).frameBytes, []⟩ := by
  unfold analyzeSlice0 analyzeWithSource
  rw [instantiateCallGraph_slice0]
  have hLeaf := analyzeCallGraph_singleton_leaf
    ⟨entry, (planFrame f).frameBytes, .forbidden, []⟩ rfl
  dsimp only at hLeaf
  simp only [slice0CallGraph, lcbFrameBytes, lcbPlanFrameSource, hLeaf, appendUniquePremises]

end Concrete.Backend.StackBound

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.lcbFrameBytes.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.lcbPlanFrameSource.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.slice0Skeleton.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.slice0CallGraph.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.lcbInputCallGraph.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.analyzeSlice0.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.checkSlice0Budget.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.checkLCBInputBudget.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.enforceLCBInputBudget.eq_1
