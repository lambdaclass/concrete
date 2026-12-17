import Concrete.Driver.NoOverRefusal
import Concrete.Driver.Slice0Registration
import Concrete.Stages
import Concrete.Native.Runner

/-!
# Theorems the wrong-compiler catalogue found missing (rounds 3 to 6)

Each `def … : Prop` below is the exact statement of a theorem that no theorem target states
today and that would stop the mutants named in its doc comment: under each of them, one of the
mutant's witnesses (recorded in `docs/slice0/WRONG_COMPILER.md`) is a counterexample. Each names
the roadmap row it belongs to. The statements are not proved here. Two left this list when they were
proved: `Driver.defaultBudgetIsDecided`, which stops R3 (`budgetCut_not_decided` is its control), and
`Driver.NoOverRefusal.no_internal_failure`, stated below for the sources `concrete build` loads.
`cliRouteKey_inert` is not about a missing theorem: it shows that mutant E2 changes neither phase
`concrete build` runs. `InventoryDigestsRetainedFiles` has no control here. The default `lake build`
elaborates this module, which checks the statements against the current definitions.

The image checker's soundness (R-0754), which would stop N2, N4, N5, N7, V1, V2 and V6, is not
stated here: its contract belongs to the image-checker stream (`wip/image-checker-m1`, which owns
`ImageClaim` and the checker theorem). Its obligation is recorded as text in
`docs/slice0/WRONG_COMPILER.md` (round 6).
-/

namespace WrongCompiler.Gaps

open Concrete Concrete.Interfaces

-- No longer a gap (R-0759, ISS-0193): `Driver.NoOverRefusal.no_internal_failure`, here for every
-- source `concrete build` can load, on every profile and route. False under F5, L2, S1, S2 and R2: under
-- each, the registered run of a witness fails with `stage validation failed`, which the CLI reports as
-- `INTERNAL`.
example (profile : Interfaces.Profile) (route : Route) (input : Stages.Input) (failure : Driver.Failure)
    (ran : Driver.run (Driver.production profile) route input.stageSource = .error failure) :
    (failure.toRefusal profile.backend).exitCode ≠ 4 :=
  have wf : Source.WF input.stageSource := (congrArg Option.isSome input.loaded :)
  Driver.NoOverRefusal.no_internal_failure wf rfl ran

/-- Control of a theorem that is no longer a gap: `Driver.defaultBudgetIsDecided` states
`Driver.BudgetIsDecided` of the compiler's `ssaWorkOf`, and the predicate is false for R3's (the
same definition with the default 640,000), so it does not hold whatever the compiler's constant
is. -/
theorem budgetCut_not_decided :
    ¬ Driver.BudgetIsDecided fun settings => settings.ssaWorkTicks.getD 640000 :=
  fun h => absurd (h ⟨none, none, none, []⟩) (by decide)

/-- **E2 changes nothing.** For either backend and every profile, `concrete build`'s registration
(`Driver.cliClaims`) selects an instance at the checked route's key and one at the unchecked route's,
and the two run the same source phase and the same target phase on every input. `selectBuild` uses a
selection only for these two phases (read in its source, not proved). -/
theorem cliRouteKey_inert (b : BackendKind) (p : Driver.ProfileFor b) :
    ∃ checked unchecked,
      Driver.selectClaim Driver.cliClaims ⟨ConcreteSpec.StageInterface.slice0, b, .checked⟩ p
        (Driver.cliClaim ⟨ConcreteSpec.StageInterface.slice0, b, .checked⟩) = .ok checked ∧
      Driver.selectClaim Driver.cliClaims ⟨ConcreteSpec.StageInterface.slice0, b, .unchecked⟩ p
        (Driver.cliClaim ⟨ConcreteSpec.StageInterface.slice0, b, .unchecked⟩) = .ok unchecked ∧
      checked.sourcePhase = unchecked.sourcePhase ∧ checked.finish = unchecked.finish := by
  refine ⟨_, _, Driver.cliClaims_select b .checked p, Driver.cliClaims_select b .unchecked p, ?_⟩
  cases b <;> exact ⟨rfl, rfl⟩

/-- **The published inventory digests the retained files** (7d.4 of R-0743, under
`P_digest_binding`). The `sha256sum` inventory of a run lists the SHA-256 of exactly the
(name, bytes) pairs `Trace.files` gives, which `verifyRetained` compares with the files on disk.
Today this holds by the definition of `Trace.inventory`, and no theorem states it:
`Native.Trace.inventory_lines` (R-0754) proves only that every file's line is listed, which stops
P2. A change that only adds lines is caught only by two checks of the dual-route harness on the CLI's
published files: `bounded_inventory_holds` (`scripts/checks/lib/bounded.sh`), which compares the
inventory byte for byte with the digests it recomputes from the files, and `native_trace_check.lean`'s
comparison of each trace record's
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
