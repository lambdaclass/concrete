import Concrete.Driver.Registry
import Concrete.Stages
import Concrete.Theorem
import Concrete.Certificate
import Concrete.Native.Runner

/-!
# Theorems the wrong-compiler catalogue found missing (rounds 3 and 4)

Each `def … : Prop` below is the exact statement of a theorem that no theorem target states
today and that would stop the mutants named in its doc comment: under each of them, one of the
mutant's witnesses (recorded in `docs/slice0/WRONG_COMPILER.md`) is a counterexample, or, for a
checker's soundness theorem, the checker refuses the mutant's output. Each names the roadmap row
it belongs to. The statements are not proved here, with one exception: `DefaultBudgetIsDecided`
holds for today's definitions (`defaultBudgetIsDecided` below) but lives in no theorem target, so
a mutant of the default passes the theorem build. What this file proves are controls about the
statements themselves: that none is vacuous. Elaborating it checks them against the current
definitions:

    lake env lean scripts/checks/compiler/wrong_compiler_gaps.lean

A statement whose subject does not exist yet (the image checker of R-0754) takes it as a
parameter, and its doc comment says what the row supplies.
-/

namespace WrongCompiler.Gaps

open Concrete Concrete.Interfaces Concrete.ImageTheorem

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
  fun h => absurd (h ⟨none, none⟩) (by decide)

/-- What R-0754 supplies on one target: the verifier-owned reference (which must be the
registry's entry, `nativeReference`), the verifier's execution policy, the checker, and the
witness images it qualifies on (done-when (4): a checked-success and an unchecked-trap witness
per producer, as profile, source path, admitted Core and published image bytes). -/
structure ImageChecker (target : Backend.LCB.Target) where
  Env : Type
  reference : TargetReference Env target
  policy : ExecutionPolicy Env
  /-- The checker: it reads the published executable itself, independent of the producing
  backend, for the profile the receipt records. -/
  accepts : ImageTheorem.Profile → String → Elab.Output → ByteArray → Bool
  witnesses : List (ImageTheorem.Profile × String × Elab.Output × ByteArray)

/-- The checker's reference, at a profile on its target. -/
def ImageChecker.referenceAt {target : Backend.LCB.Target} (c : ImageChecker target)
    (profile : ImageTheorem.Profile) (h : profile.target = target) :
    TargetReference c.Env profile.target :=
  h ▸ c.reference

/-- **Soundness of the final-image checker** (R-0754, done-when (1), (2) and (4)), for one target
and one image claim (`Certificate.ImageClaim`: `conditionalStack` or `provedStack`):

- the checker's reference is the verifier-owned registry's entry for the target (so the statement
  is false while `nativeReference` has none: `imageCheckerSound_needs_registry`);
- the checker accepts every witness image, there is at least one, and each is for the target;
- for every profile on the target and every native model that follows the verifier's policy
  (`ExecutionPolicy.Anchors`), an image the checker accepts satisfies the claim's exact
  proposition `ImageClaim.proposition`: it decodes, it has a readiness witness (an environment
  under `RunReady`), it is `ImageCorrect` (prefix-safe in every environment under `LaunchReady`,
  a maximal refinement of the source in every environment under `RunReady`, and, when the source
  terminates, observed in every environment under `RunReady`) and, for `provedStack`,
  `ImageStackAdequate`.

Which bytes are the pristine witness images is R-0754's to fix (its golden images); this
statement does not check that the listed images are the compiler's output.

Stops, by the checker refusing the mutant's image (R-0757 counts "R-0754's image checker"):
N2, N5 and N7 (altered runtime bytes: a trap exits 133, a trap writes no line, an exit with 255
traps), V1, V2 and V6 (the LLVM component's return and trap words; the checker covers LLVM images
directly or through R-0754's whole-image equivalence) and N4 (the AMD64 frame, whose bytes the
checker decodes). -/
def ImageCheckerSound (target : Backend.LCB.Target) (claim : Certificate.ImageClaim)
    (c : ImageChecker target) : Prop :=
  nativeReference target = some ⟨c.Env, c.reference⟩ ∧
  c.witnesses ≠ [] ∧
  (∀ w ∈ c.witnesses, w.1.target = target ∧ c.accepts w.1 w.2.1 w.2.2.1 w.2.2.2 = true) ∧
  ∀ (profile : ImageTheorem.Profile) (h : profile.target = target)
    (n : NativeModels c.Env profile (c.referenceAt profile h)) (path : String) (core : Elab.Output)
    (exe : ByteArray),
    c.policy.Anchors n → c.accepts profile path core exe = true →
      claim.proposition n path core exe

/-- Control: against a registry with no entry for the target the statement is false, whatever
the checker, so it cannot be proved before R-0754 registers a reference. -/
theorem imageCheckerSound_needs_registry {target : Backend.LCB.Target}
    {claim : Certificate.ImageClaim} {c : ImageChecker target}
    (empty : nativeReference target = none) : ¬ ImageCheckerSound target claim c := by
  intro ⟨registered, _⟩
  rw [empty] at registered
  cases registered

/-- Control, today: the registry is empty on every target, so the statement is false for every
target, claim and checker. When R-0754 registers a reference this stops elaborating for that
target, and the statement can become a theorem there. -/
example (target : Backend.LCB.Target) (claim : Certificate.ImageClaim) (c : ImageChecker target) :
    ¬ ImageCheckerSound target claim c :=
  imageCheckerSound_needs_registry (by cases target <;> rfl)

/-- Control: a checker that accepts nothing does not satisfy the statement (it must accept its
witness images, and it has one). -/
theorem imageCheckerSound_needs_acceptance {target : Backend.LCB.Target}
    {claim : Certificate.ImageClaim} {c : ImageChecker target}
    (none_accepted : ∀ profile path core exe, c.accepts profile path core exe = false) :
    ¬ ImageCheckerSound target claim c := by
  intro ⟨_, nonempty, accepted, _⟩
  match hw : c.witnesses, nonempty with
  | w :: _, _ =>
    have := (accepted w (by simp [hw])).2
    rw [none_accepted] at this
    cases this

/-- What the statement gives an accepted image: among the rest, the readiness witness of
`ImageClaim.proposition`, an environment in which the image is ready to run. -/
theorem ImageCheckerSound.ready {target : Backend.LCB.Target} {claim : Certificate.ImageClaim}
    {c : ImageChecker target} (sound : ImageCheckerSound target claim c)
    (profile : ImageTheorem.Profile) (h : profile.target = target)
    (n : NativeModels c.Env profile (c.referenceAt profile h)) (path : String) (core : Elab.Output)
    (exe : ByteArray) (anchored : c.policy.Anchors n) (accepted : c.accepts profile path core exe = true) :
    ∃ env, RunReady n exe env :=
  (sound.2.2.2 profile h n path core exe anchored accepted).2.1

/-- **The published inventory digests the retained files** (7d.4 of R-0743, under
`P_digest_binding`). The `sha256sum` inventory of a run lists the SHA-256 of exactly the
(name, bytes) pairs `Trace.files` gives, which `verifyRetained` compares with the files on disk.
Today this holds by the definition of `Trace.inventory`, and nothing states it: a change to the
definition is caught only by two checks of the dual-route harness on the CLI's published files,
`sha256sum -c` of the inventory and `native_trace_check.lean`'s comparison of each trace record's
ordered output digests with the inventory's rows. It says nothing about the
bytes on disk, which `verifyRetained` checks at run time under `P_build_orchestration` until
7d.4's offline replay checker (`concrete verify`) re-derives the trace.

Stops P2: its inventory pairs each job's output names with its input bytes. -/
def InventoryDigestsRetainedFiles : Prop :=
  ∀ (plan : Native.Plan) (trace : Native.Trace),
    Native.Trace.inventory plan trace =
      String.join ((trace.files plan).map fun (path, bytes) =>
        s!"{(NativePolicy.hexDigest bytes).getD "unhashable"}  {path}\n")

end WrongCompiler.Gaps
