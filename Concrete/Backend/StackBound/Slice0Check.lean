import Concrete.Backend.StackBound
import ConcreteSpec.StageInterface
import Concrete.Interfaces.Carriers
import LeanCompilerBackend.Verified.Plans

/-!
# Internal Slice 0 LCB Body-Frame Fact (`planFrame`)

Defines the internal LCB `concrete_body` body-frame source
(`lcbPlanFrameSource : FrameSizeSource Source.Function`, backed by LCB's verified pre-emission
frame planner `LeanCompilerBackend.Verified.planFrame`) and `analyzeSlice0BodyFrame`.

**Scope (2026-12-09 interim Coordinator Ruling under Amendment 2026-12-06):**
`lcbBodyFrameBytes` and `analyzeSlice0BodyFrame` report only the internal pre-emission body frame
bytes of `concrete_body` at the `StackMIR` / `TypedA64` boundary — **excluding** the return
address, saved frame pointer, `main`, `concrete_rt_write_all`, startup (`crt0`), and libc.
This fact is **never** compared against `[policy] max-stack-bytes` and **never** accepts or
refuses a build as if it were the final linked image's stack bound. Whole-image stack bounds and
enforcement on both LLVM and LCB wait for final linked binary decoding (R-0754, ELF reader on
`wip/image-checker-m1`).

Separated from `Concrete.Backend.StackBound.Slice0` so the development and installed CLIs
(`Main`, `nix/PackageMain`) link without pulling in proof-only LCB abstract-machine modules
(`LeanCompilerBackend.Verified.Machine`).
-/

namespace Concrete.Backend.StackBound

open ConcreteSpec.Core (FnId)
open Concrete.Interfaces (Profile LCBInput)
open LeanCompilerBackend.Verified

/-- Canonical entry function identity for Slice 0 (`ConcreteSpec.StageInterface.earlyEntry`). -/
abbrev slice0EntryId : FnId := ConcreteSpec.StageInterface.earlyEntry

/-- Internal LCB `concrete_body` body frame bytes from LCB's pre-emission frame planner
(`planFrame`), never from BIR virtual slot counts (R-0581). Excludes return address, saved frame
pointer, `main`, `concrete_rt_write_all`, startup, and libc; never compared against
`[policy] max-stack-bytes`. -/
def lcbBodyFrameBytes (f : Source.Function) : Nat := (planFrame f).frameBytes

/-- Internal `FrameSizeSource` backed by LCB's verified pre-emission frame planner
`LeanCompilerBackend.Verified.planFrame` (covers `concrete_body` body frame bytes only —
excludes return address, saved frame pointer, `main`, `concrete_rt_write_all`, startup, and libc;
never used as a whole-image stack bound for `[policy] max-stack-bytes`). -/
def lcbPlanFrameSource : FrameSizeSource Source.Function where
  kind := .lcbPlanFrame
  frameBytes := fun f => some (planFrame f).frameBytes
  callOverhead := fun _ _ => 0
  foreignCallOverhead := fun _ _ => 0
  sourcePremises := []

/-- Build the Slice 0 single-function call-graph skeleton for an LCB `Source.Function`. -/
def slice0Skeleton (entry : FnId) (f : Source.Function) : CallGraphSkeleton Source.Function :=
  { functions := [{ id := entry, payload := f, recursion := .forbidden, calls := [] }] }

/-- Build the Slice 0 single-function leaf call graph carrying `lcbBodyFrameBytes f`. -/
def slice0CallGraph (entry : FnId) (f : Source.Function) : CallGraph :=
  { functions := [{ id := entry, frameBytes := lcbBodyFrameBytes f, recursion := .forbidden, calls := [] }] }

/-- Build the Slice 0 leaf call graph directly from a registered `LCBInput` handoff. -/
def lcbInputCallGraph {profile : Profile} (entry : FnId) (output : LCBInput profile) : CallGraph :=
  slice0CallGraph entry output.body

theorem instantiateCallGraph_slice0 (entry : FnId) (f : Source.Function) :
    instantiateCallGraph lcbPlanFrameSource (slice0Skeleton entry f) =
      .ok (slice0CallGraph entry f) := by
  simp [instantiateCallGraph, instantiateCallGraph.go, lcbPlanFrameSource, slice0Skeleton,
    slice0CallGraph, lcbBodyFrameBytes]

/-- Compute the internal Slice 0 LCB `concrete_body` body-frame fact through the backend-parametric
`analyzeWithSource` engine instantiated with `lcbPlanFrameSource`. This is an internal body-frame
fact only (excluding return address, saved frame pointer, `main`, `concrete_rt_write_all`,
startup, and libc), never compared against `[policy] max-stack-bytes`. -/
def analyzeSlice0BodyFrame (entry : FnId) (f : Source.Function) :
    Except StackBoundError StackBoundReport :=
  analyzeWithSource lcbPlanFrameSource (slice0Skeleton entry f) entry

/-- Human-readable detail for a `StackBoundError` when rendering policy refusals or facts. -/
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

/-- On a Slice 0 leaf function, `analyzeSlice0BodyFrame` reduces exactly to
`(planFrame f).frameBytes` with no premises. -/
theorem analyzeSlice0BodyFrame_eq (entry : FnId) (f : Source.Function) :
    analyzeSlice0BodyFrame entry f = .ok ⟨entry, (planFrame f).frameBytes, []⟩ := by
  unfold analyzeSlice0BodyFrame analyzeWithSource
  rw [instantiateCallGraph_slice0]
  have hLeaf := analyzeCallGraph_singleton_leaf
    ⟨entry, (planFrame f).frameBytes, .forbidden, []⟩ rfl
  dsimp only at hLeaf
  simp only [slice0CallGraph, lcbBodyFrameBytes, lcbPlanFrameSource, hLeaf, List.append_nil]
  simp [dedupPremises, dedupPremises.go]

end Concrete.Backend.StackBound

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.lcbBodyFrameBytes.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.lcbPlanFrameSource.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.slice0Skeleton.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.slice0CallGraph.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.lcbInputCallGraph.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.StackBound.analyzeSlice0BodyFrame.eq_1
