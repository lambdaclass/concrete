import Concrete.Driver.Registry
import Concrete.Driver.Slice0Registration
import Concrete.Stages
import Concrete.Native.Runner

/-!
# Theorems the wrong-compiler catalogue found missing (rounds 3 to 6)

Each `def … : Prop` below is the exact statement of a theorem that no theorem target states
today and that would stop the mutants named in its doc comment: under each of them, one of the
mutant's witnesses (recorded in `docs/slice0/WRONG_COMPILER.md`) is a counterexample. Each names
the roadmap row it belongs to. The statements are not proved here, with one exception:
`DefaultBudgetIsDecided` holds for today's definitions (`defaultBudgetIsDecided` below) but lives
in no theorem target, so a mutant of the default passes the theorem build. `budgetCut_not_decided`
is a control: `BudgetIsDecided` is false for R3's function. `cliRouteKey_inert` is not about a missing
theorem: it shows that mutant E2 changes neither phase `concrete build` runs.
`NoInternalFailure` and `InventoryDigestsRetainedFiles` have no control here. Elaborating the file
checks the statements against the current definitions:

    lake env lean scripts/checks/compiler/wrong_compiler_gaps.lean

The image checker's soundness (R-0754), which would stop N2, N4, N5, N7, V1, V2 and V6, is not
stated here: its contract belongs to the image-checker stream (`wip/image-checker-m1`, which owns
`ImageClaim` and the checker theorem). Its obligation is recorded as text in
`docs/slice0/WRONG_COMPILER.md` (round 6).
-/

namespace WrongCompiler.Gaps

open Concrete Concrete.Interfaces

/-- **No internal failure** (R-0759, its "no over-refusal" clause, restricted to what can be stated
before R-0500 gives each decided rule its judgment). On every profile and route, for every source
`concrete build` can load (`Stages.Input`, whose stage source is a slice-0 source naming a file
of its project), the registered chain's failure is never one the CLI reports as internal (exit
4, `INTERNAL`): a validator
refusal (`StageFailure.validationFailed`), an invalid stage input, an admission fragment or
missing location, or an intra-IR pass failure. Every refusal it makes is then a source refusal
(exit 1) or a limit (exit 2). The validators stay sound either way; this states that they never
fire on the producers' own output.

Stops F5, L2, S1, S2 and R2: under each, the registered run of a witness fails with `stage
validation failed`, which the CLI reports as `INTERNAL`: `residual_trap` on the unchecked route
(F5, L2, S1), `chain` on the checked route (S2) and `self_add` on the unchecked route (R2). -/
def NoInternalFailure : Prop :=
  ∀ (profile : Interfaces.Profile) (route : Route) (input : Stages.Input) (failure : Driver.Failure),
    Driver.run (Driver.production profile) route input.stageSource = .error failure →
      (failure.toRefusal profile.backend).exitCode ≠ 4

/-- The default of `[budgets] ssa-work-ticks` the
[2026-12-06 decision](../../../docs/decisions.md#decided-2026-12-06-ssa-work-ticks) fixes, written
here from the decision record and not from the compiler's `Driver.productionSSAWork`, so a change
to the compiler's constant does not change it. R-0759's budget rule is to make it a `ConcreteSpec`
constant outside the compiler's sources. -/
def decidedSSAWorkTicks : Nat := 64000000

/-- A function giving the effective SSA work limit of a manifest's settings uses the decided
default when the key is absent and the key's value otherwise. -/
def BudgetIsDecided (workOf : ConcreteSpec.Project.Manifest.Settings → Nat) : Prop :=
  ∀ settings, workOf settings = settings.ssaWorkTicks.getD decidedSSAWorkTicks

/-- **The default SSA work budget is the decided one** (R-0759: "each budget the slice-0
`Concrete.toml` pin enforces needs a decided rule"), for the compiler's `Driver.ssaWorkOf`. It
holds today (`defaultBudgetIsDecided`), but no theorem target states it: the default is pinned
only by fixtures (`Concrete/Certificate.lean`), which is what stops R3.

Stops R3 (the default cut from 64,000,000 to 640,000): `ssaWorkOf` of a manifest without the key
is then 640,000 (`budgetCut_not_decided`). -/
def DefaultBudgetIsDecided : Prop := BudgetIsDecided Driver.ssaWorkOf

/-- Control: the statement holds for today's compiler. -/
theorem defaultBudgetIsDecided : DefaultBudgetIsDecided := fun _ => rfl

/-- Control: the statement is false for R3's `ssaWorkOf` (the same definition with the default
640,000), so it does not hold whatever the compiler's constant is. -/
theorem budgetCut_not_decided :
    ¬ BudgetIsDecided fun settings => settings.ssaWorkTicks.getD 640000 :=
  fun h => absurd (h ConcreteSpec.Project.Manifest.Settings.standalone) (by decide)

/-- **E2 changes nothing.** The selection `concrete build` makes under the unchecked route's key runs the
same source phase and the same target phase as the one it makes under the checked route's, for either
backend, at every profile and on every input. `selectBuild` uses a selection only for these two phases. -/
theorem cliRouteKey_inert (b : BackendKind) (p : Driver.ProfileFor b)
    (checked : Driver.ClaimSelection (fun _ => Unit) ⟨ConcreteSpec.StageInterface.slice0, b, .checked⟩ p)
    (unchecked : Driver.ClaimSelection (fun _ => Unit) ⟨ConcreteSpec.StageInterface.slice0, b, .unchecked⟩ p)
    (atChecked : Driver.selectClaim Driver.cliClaims ⟨ConcreteSpec.StageInterface.slice0, b, .checked⟩ p
      (Driver.cliClaim ⟨ConcreteSpec.StageInterface.slice0, b, .checked⟩) = .ok checked)
    (atUnchecked : Driver.selectClaim Driver.cliClaims ⟨ConcreteSpec.StageInterface.slice0, b, .unchecked⟩ p
      (Driver.cliClaim ⟨ConcreteSpec.StageInterface.slice0, b, .unchecked⟩) = .ok unchecked) :
    checked.sourcePhase = unchecked.sourcePhase ∧ checked.finish = unchecked.finish := by
  cases b <;> cases atChecked <;> cases atUnchecked <;> exact ⟨rfl, rfl⟩

/-- **The published inventory digests the retained files** (7d.4 of R-0743, under
`P_digest_binding`). The `sha256sum` inventory of a run lists the SHA-256 of exactly the
(name, bytes) pairs `Trace.files` gives, which `verifyRetained` compares with the files on disk.
Today this holds by the definition of `Trace.inventory`, and no theorem states it:
`Native.Trace.inventory_lines` (R-0754) proves only that every file's line is listed, which stops
P2. A change that only adds lines is caught only by two checks of the dual-route harness on the CLI's published files,
`sha256sum -c` of the inventory and `native_trace_check.lean`'s comparison of each trace record's
ordered output digests with the inventory's rows (which it also compares with the plan's roots and
the files on disk). It says nothing about the
bytes on disk, which `verifyRetained` checks at run time under `P_build_orchestration` until
7d.4's offline replay checker (`concrete verify`) re-derives the trace.

Stops P2: its inventory pairs each job's output names with its input bytes. -/
def InventoryDigestsRetainedFiles : Prop :=
  ∀ (plan : Native.Plan) (trace : Native.Trace),
    Native.Trace.inventory plan trace =
      String.join ((trace.files plan).map fun (path, bytes) =>
        s!"{(NativePolicy.hexDigest bytes).getD "unhashable"}  {path}\n")

end WrongCompiler.Gaps
