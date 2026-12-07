import ConcreteSpec.Spec.Ident
import ConcreteSpec.Spec.Transition
import ConcreteSpec.Proofs.Brand
import ConcreteSpec.Proofs.Checker
import ConcreteSpec.Proofs.Cleanup
import ConcreteSpec.Proofs.Slice1
import ConcreteSpec.Spec.Basics
import ConcreteSpec.Spec.Brand
import ConcreteSpec.Spec.Cleanup
import ConcreteSpec.Spec.Examples
import ConcreteSpec.Spec.Slice1Checker
import ConcreteSpec.Spec.Slice1Ownership
import ConcreteSpec.Spec.Slice1Semantics
import ConcreteSpec.Spec.Slice1Syntax

/-!
# The examples of the specification derived from the general theorems (non-vacuity witnesses)

The cleanup traces and the brand refusal that the specification states directly are derived here again from
`defer_cleanup_releases` and `brand_mismatch_refused`, which shows that those theorems apply to
them.

PROPOSED: not normative until the owner freezes Core (ROADMAP A2c). See `ConcreteSpec/README.md`.
-/

namespace ConcreteSpec.Examples
open ConcreteSpec

theorem add0_ok : BodyOk decls inputCtx add0 (.ret (.copy s₂)) := bodyOkB_iff.mp (by decide)

/-- For every input value the accepted body `add0` neither gets stuck nor traps: the input is
bounded only by its type, and that is the evidence that admits the sum. -/
theorem add0_never_stuck (n : Int) (h : IntTy.u8.inRange n = true) (fuel : Nat) (w : Stuck) :
    runBody decls fuel 0 (inputEnv n) add0 (.ret (.copy s₂)) ≠ .stuck w :=
  runBody_safe add0_ok
    (.cons (fun _ => ⟨_, rfl, .scalar (.int h)⟩) (fun _ hs => by cases hs) (fun _ _ h => by cases h) .nil)
    fuel 0 w

theorem add0_never_traps (n : Int) (h : IntTy.u8.inRange n = true) (fuel : Nat) (k : Trap)
    (site : Core.SiteId) : runBody decls fuel 0 (inputEnv n) add0 (.ret (.copy s₂)) ≠ .done (.trapped k.kind site) :=
  runBody_ne_trap add0_ok
    (.cons (fun _ => ⟨_, rfl, .scalar (.int h)⟩) (fun _ hs => by cases hs) (fun _ _ h => by cases h) .nil)
    fuel 0 k site

end ConcreteSpec.Examples

namespace ConcreteSpec.Cleanup

/-- The theorem applied to `return`: with every call returning, that is the whole trace. -/
example : RunCleanup (fun _ => true) (pending stack)
    [.call desV, .release ⟨7, 2⟩, .call desB, .call relA] .done :=
  ((defer_cleanup_releases (ok := fun _ => true) stack_reg (e := .ret) (by decide) rfl).1
    (by decide) _ _).mpr ⟨rfl, rfl⟩

/-- If `destroy(b)` traps on `return`, `destroy(v)` ran and released its loan first, and
`give_up(a)` never runs. -/
example : RunCleanup (fun d => d != desB) (pending stack)
    [.call desV, .release ⟨7, 2⟩, .call desB] .trapped :=
  ((defer_cleanup_releases (ok := fun d => d != desB) stack_reg (e := .ret) (by decide) rfl).2.2.1
    [desV] desB [relA] rfl (by decide) (by decide) _ _).mpr ⟨rfl, rfl⟩

/-- If `destroy(v)` itself traps on `return` while holding loan 7, the trace stops at that call:
loan 7 is not released by cleanup, and `destroy(b)` and `give_up(a)` never run. -/
example : RunCleanup (fun d => d != desV) (pending stack) [.call desV] .trapped :=
  ((defer_cleanup_releases (ok := fun d => d != desV) stack_reg (e := .ret) (by decide) rfl).2.2.1
    [] desV [desB, relA] rfl (by decide) (by decide) _ _).mpr ⟨rfl, rfl⟩

/-- Falling off the block runs `destroy(c)`; `continue L2` also runs `destroy(d)`; `break L1`
(the outer label) also runs `destroy(v)` and releases its loan; each through the theorem. -/
example : RunCleanup (fun _ => true) [desC] [.call desC] .done :=
  ((defer_cleanup_releases (ok := fun _ => true) stack2_reg (e := .fallthrough) (by decide)
    (fs := [⟨.block, [desC]⟩]) rfl).1 (by decide) _ _).mpr ⟨rfl, rfl⟩

example : RunCleanup (fun _ => true) [desC, desD] [.call desC, .call desD] .done :=
  ((defer_cleanup_releases (ok := fun _ => true) stack2_reg (e := .cont 2) (by decide)
    (fs := [⟨.block, [desC]⟩, ⟨.loopBody 2, [desD]⟩]) rfl).1 (by decide) _ _).mpr ⟨rfl, rfl⟩

example : RunCleanup (fun _ => true) [desC, desD, desV]
    [.call desC, .call desD, .call desV, .release ⟨7, 2⟩] .done :=
  ((defer_cleanup_releases (ok := fun _ => true) stack2_reg (e := .brk 1) (by decide)
    (fs := [⟨.block, [desC]⟩, ⟨.loopBody 2, [desD]⟩, ⟨.loopBody 1, [desV]⟩]) rfl).1
    (by decide) _ _).mpr ⟨rfl, rfl⟩

/-- `continue L1` (the outer label) unwinds the same scopes as `break L1`, then tests `L1`'s
condition again (F7). -/
example : RunCleanup (fun _ => true) [desC, desD, desV]
    [.call desC, .call desD, .call desV, .release ⟨7, 2⟩] .done :=
  ((defer_cleanup_releases (ok := fun _ => true) stack2_reg (e := .cont 1) (by decide)
    (fs := [⟨.block, [desC]⟩, ⟨.loopBody 2, [desD]⟩, ⟨.loopBody 1, [desV]⟩]) rfl).1
    (by decide) _ _).mpr ⟨rfl, rfl⟩

end ConcreteSpec.Cleanup

namespace ConcreteSpec.Brand

/-- The brand-mismatch example of `Spec/Brand.lean`, derived from `brand_mismatch_refused`. -/
example : ¬ Ok [10, 11] [(⟨1⟩, .heap 10), (⟨0⟩, .alloc 11)] [.use ⟨1⟩ ⟨0⟩] [(⟨1⟩, .heap 10), (⟨0⟩, .alloc 11)] :=
  (brand_mismatch_refused rfl rfl (by decide)).1

end ConcreteSpec.Brand
