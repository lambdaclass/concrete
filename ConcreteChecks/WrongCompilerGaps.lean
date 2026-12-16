import Concrete.Driver.NoOverRefusal
import Concrete.Stages
import Concrete.Native.Runner

/-!
# Theorems the wrong-compiler catalogue found missing (rounds 3 to 6)

Each `def … : Prop` below is the exact statement of a theorem that no theorem target states
today and that would stop the mutants named in its doc comment: under each of them, one of the
mutant's witnesses (recorded in `docs/slice0/WRONG_COMPILER.md`) is a counterexample. Each names
the roadmap row it belongs to. The statements are not proved here. The file's theorems are
`noInternalFailure_of_validatorsComplete` and `accepted_or_budget_of_validatorsComplete`, which
derive `NoInternalFailure` and the stronger "accepted or stopped at a budget" from
`ValidatorsComplete`, and `budgetCut_not_decided`, the control of `Driver.defaultBudgetIsDecided`:
that theorem stops R3 and left this list when it joined the trust report.
`NoInternalFailure` and `InventoryDigestsRetainedFiles` have no control here. The default `lake build`
elaborates this module, which checks the statements against the current definitions.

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
(exit 1), a resource limit or a backend-profile refusal (both exit 2). So this is weaker than "no
valid program is refused": it would still hold if LCB's admission refused one as an unsupported
feature (`BACKEND-PROFILE`, exit 2). `ValidatorsComplete` excludes that too
(`accepted_or_budget_of_validatorsComplete`).

False under F5, L2, S1, S2 and R2, which theorems about the SSA producer (`Concrete.Memory.Slice0SSA`)
now stop: under each, the registered run of a witness fails with `stage
validation failed`, which the CLI reports as `INTERNAL`: `residual_trap` on the unchecked route
(F5, L2, S1), `chain` on the checked route (S2) and `self_add` on the unchecked route (R2). -/
def NoInternalFailure : Prop :=
  ∀ (profile : Interfaces.Profile) (route : Route) (input : Stages.Input) (failure : Driver.Failure),
    Driver.run (Driver.production profile) route input.stageSource = .error failure →
      (failure.toRefusal profile.backend).exitCode ≠ 4

/-- **What "no over-refusal" still lacks**: on what the registered producers compute from a prepared
slice-0 program, the two validators of `Driver.NoOverRefusal.Unexcluded` refuse only for a resource
limit. It excludes both kinds of other refusal, internal failures (exit 4) and backend-profile refusals
(exit 2). Its two constructors
are the two statements left to prove, for the Memory program `memory` a run lowers to:

* the SSA renaming check (`SSARenamingCheck.producerCheck`) of the candidate register lowering builds
  from `memory` does not reject it, given all the work it needs;
* `LeanCompilerBackend.Verified.validateSource` accepts the body the LCB emitter gives for the BIR
  program built from `memory`, or refuses it for a job limit.

Not proved (R-0759, ISS-0193). -/
def ValidatorsComplete : Prop :=
  ∀ (profile : Interfaces.Profile) (memory : Memory.ReferenceSSA.EarlyMem ConcreteSpec.StageInterface.slice0 profile)
    (failure : StageFailure), ¬ Driver.NoOverRefusal.Unexcluded profile memory failure

/-- `ValidatorsComplete` is enough: `Driver.NoOverRefusal.internal_unexcluded` excludes every other
internal failure. -/
theorem noInternalFailure_of_validatorsComplete (complete : ValidatorsComplete) : NoInternalFailure :=
  fun profile _ input _ ran internal =>
    have wf : Source.WF input.stageSource :=
      (congrArg Option.isSome input.loaded :)
    have ⟨_, _, memory, _, refused⟩ := Driver.NoOverRefusal.internal_unexcluded wf rfl ran internal
    complete profile memory _ refused

/-- `ValidatorsComplete` leaves only acceptance and the named budgets for a slice-0 program no rule
forbids: `Unexcluded` goes from `Driver.NoOverRefusal.accepted_or_stopped`. -/
theorem accepted_or_budget_of_validatorsComplete (complete : ValidatorsComplete) {profile : Interfaces.Profile}
    {route : Route} {input : ConcreteSpec.StageInterface.Source} (wf : Source.WF input)
    (slice : input.slice = ConcreteSpec.StageInterface.slice0)
    (allowed : ∀ rule, ¬ Driver.Refusals.Forbids route input rule) :
    (∃ output, Driver.run (Driver.production profile) route input = .ok output) ∨
      Driver.Refusals.DigitLimited profile route input ∨
      ∃ failure memory, Driver.run (Driver.production profile) route input = .error (.stage failure) ∧
        Driver.NoOverRefusal.RunMemory profile memory route input ∧
        Driver.NoOverRefusal.BudgetStop profile memory failure := by
  rcases Driver.NoOverRefusal.accepted_or_stopped wf slice allowed with
    accepted | digits | ⟨failure, ran, memory, computed, budget | refused⟩
  · exact .inl accepted
  · exact .inr (.inl digits)
  · exact .inr (.inr ⟨failure, memory, ran, computed, budget⟩)
  · exact (complete profile memory failure refused).elim

/-- Control of a theorem that is no longer a gap: `Driver.defaultBudgetIsDecided` states
`Driver.BudgetIsDecided` of the compiler's `ssaWorkOf`, and the predicate is false for R3's (the
same definition with the default 640,000), so it does not hold whatever the compiler's constant
is. -/
theorem budgetCut_not_decided :
    ¬ Driver.BudgetIsDecided fun settings => settings.ssaWorkTicks.getD 640000 :=
  fun h => absurd (h ⟨none, none, none, []⟩) (by decide)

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
