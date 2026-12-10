import Concrete.Driver.Registry
import Concrete.Stages
import Concrete.Theorem
import Concrete.Certificate
import Concrete.Native.Runner

/-!
# Theorems the wrong-compiler catalogue found missing (rounds 3 to 5)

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
parameter, and its doc comment says what the row supplies. What the verifier fixes (the image
checker's reference, execution policy and witness images) is not a parameter: it is a registry
definition, empty today (`verifierRegistry`).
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

/-- One producer witness R-0754's done-when (4) requires on each target: a backend, a route and
the slice-0 program whose production image on them the checker must accept. They are the
programs of the image-checker branch's golden images (`tests/golden/native_image/<target>/`,
`answer-{lcb,llvm}.exe` and `trap-{lcb,llvm}.exe`): `answer.con` on the checked route (a checked
success, exit 42) and `trap.con` on the unchecked route (an unchecked trap, exit 134). -/
structure WitnessProgram where
  backend : BackendKind
  route : Route
  path : String
  deriving DecidableEq

/-- The four witnesses: a checked-success and an unchecked-trap witness for each producer. -/
def witnessPrograms : List WitnessProgram :=
  [⟨.lcb, .checked, "tests/slice0/answer.con"⟩, ⟨.lcb, .unchecked, "tests/slice0/trap.con"⟩,
    ⟨.llvm, .checked, "tests/slice0/answer.con"⟩, ⟨.llvm, .unchecked, "tests/slice0/trap.con"⟩]

/-- A registered witness image: its program, the profile it was built at, the admitted Core of its
source and the published image bytes. -/
structure WitnessImage where
  program : WitnessProgram
  profile : ImageTheorem.Profile
  core : Elab.Output
  image : ByteArray

/-- The verifier-owned entry R-0754 registers for one target: the reference (which must be the
one `nativeReference` registers), the verifier's execution policy and the witness images. The
checker supplies none of them. Today `nativeReference` carries only the reference; R-0754 adds the
policy and the witnesses to that one registry (R-0754: no parallel interface), and
`verifierRegistry` stands for it here. -/
structure VerifierEntry (target : Backend.LCB.Target) where
  Env : Type
  reference : TargetReference Env target
  policy : ExecutionPolicy Env
  witnesses : List WitnessImage

/-- The entry's reference, at a profile on its target. -/
def VerifierEntry.referenceAt {target : Backend.LCB.Target} (e : VerifierEntry target)
    (profile : ImageTheorem.Profile) (h : profile.target = target) :
    TargetReference e.Env profile.target :=
  h ▸ e.reference

abbrev VerifierRegistry := (target : Backend.LCB.Target) → Option (VerifierEntry target)

/-- The verifier-owned registry of policies and witnesses: empty on every target, as
`nativeReference` is, until R-0754 registers the first checked target. -/
def verifierRegistry : VerifierRegistry := fun target => match target with
  | .x86_64Linux => none
  | .aarch64Linux => none
  | .aarch64Macos => none

/-- What R-0754's checker is: a decision on a published executable, read independently of the
producing backend, for the profile, source path and admitted Core the receipt records. -/
abbrev ImageChecker := ImageTheorem.Profile → String → Elab.Output → ByteArray → Bool

/-- Soundness of `accepts` against a registry of policies and witnesses: `ImageCheckerSound`
fixes the registry to the verifier's (`verifierRegistry`); the controls below vary it. -/
def ImageCheckerSoundAt (registry : VerifierRegistry) (target : Backend.LCB.Target)
    (claim : Certificate.ImageClaim) (accepts : ImageChecker) : Prop :=
  ∃ e, registry target = some e ∧
    nativeReference target = some ⟨e.Env, e.reference⟩ ∧
    (∀ p ∈ witnessPrograms, ∃ w ∈ e.witnesses, w.program = p) ∧
    (∀ w ∈ e.witnesses, w.profile.target = target ∧
      accepts w.profile w.program.path w.core w.image = true) ∧
    ∀ (profile : ImageTheorem.Profile) (h : profile.target = target)
      (n : NativeModels e.Env profile (e.referenceAt profile h)) (path : String)
      (core : Elab.Output) (exe : ByteArray),
      e.policy.Anchors n → accepts profile path core exe = true →
        claim.proposition n path core exe

/-- **Soundness of the final-image checker** (R-0754, done-when (1), (2) and (4)), for one target
and one image claim (`Certificate.ImageClaim`: `conditionalStack` or `provedStack`). The reference,
the execution policy and the witness images are the verifier's registry entry for the target, not
the checker's: the checker is only its decision `accepts`.

- the verifier's registry has an entry for the target, and its reference is the one
  `nativeReference` registers (so the statement is false while either is empty:
  `imageCheckerSound_needs_registry`);
- the entry registers a witness image for each of the four producer witnesses `witnessPrograms`
  (a checked-success and an unchecked-trap witness on each backend:
  `imageCheckerSound_needs_producers`), each for the target, and the checker accepts every
  registered witness image (`imageCheckerSound_needs_every_witness`: accepting one of them does not
  stand for the list);
- for every profile on the target and every native model that follows the registered policy
  (`ExecutionPolicy.Anchors`), an image the checker accepts satisfies the claim's exact
  proposition `ImageClaim.proposition`: it decodes, it has a readiness witness (an environment
  under `RunReady`), it is `ImageCorrect` (prefix-safe in every environment under `LaunchReady`,
  a maximal refinement of the source in every environment under `RunReady`, and, when the source
  terminates, observed in every environment under `RunReady`) and, for `provedStack`,
  `ImageStackAdequate`.

Not stated here, and left to R-0754's registration: that the registered witness images are the
compiler's production output for their programs (the image-checker branch compares its golden
images with the host's rebuild), and that the registered policy admits every operating-system
choice its model allows (done-when (1)'s non-vacuity of readiness). The checker cannot choose
either: both are fixed by the registry entry.

Stops, by the checker refusing the mutant's image (R-0757 counts "R-0754's image checker"):
N2, N5 and N7 (altered runtime bytes: a trap exits 133, a trap writes no line, an exit with 255
traps), V1, V2 and V6 (the LLVM component's return and trap words; the checker covers LLVM images
directly or through R-0754's whole-image equivalence) and N4 (the AMD64 frame, whose bytes the
checker decodes). -/
def ImageCheckerSound (target : Backend.LCB.Target) (claim : Certificate.ImageClaim)
    (accepts : ImageChecker) : Prop :=
  ImageCheckerSoundAt verifierRegistry target claim accepts

/-- Control: against a registry with no entry for the target the statement is false, whatever
the checker. -/
theorem imageCheckerSound_needs_registry {registry : VerifierRegistry}
    {target : Backend.LCB.Target} {claim : Certificate.ImageClaim} {accepts : ImageChecker}
    (empty : registry target = none) : ¬ ImageCheckerSoundAt registry target claim accepts := by
  intro ⟨_, registered, _⟩
  rw [empty] at registered
  cases registered

/-- Control, today: the verifier's registry is empty on every target, so the statement is false
for every target, claim and checker. When R-0754 registers an entry this stops elaborating for
that target, and the statement can become a theorem there. -/
example (target : Backend.LCB.Target) (claim : Certificate.ImageClaim) (accepts : ImageChecker) :
    ¬ ImageCheckerSound target claim accepts :=
  imageCheckerSound_needs_registry (by cases target <;> rfl)

/-- Control: an entry that lacks one of the four producer witnesses (an entry with only LCB
images, say) makes the statement false, whatever the checker. -/
theorem imageCheckerSound_needs_producers {registry : VerifierRegistry}
    {target : Backend.LCB.Target} {claim : Certificate.ImageClaim} {accepts : ImageChecker}
    {e : VerifierEntry target} (registered : registry target = some e) {p : WitnessProgram}
    (required : p ∈ witnessPrograms) (missing : ∀ w ∈ e.witnesses, w.program ≠ p) :
    ¬ ImageCheckerSoundAt registry target claim accepts := by
  intro ⟨e', registered', _, covered, _⟩
  rw [registered] at registered'
  cases registered'
  obtain ⟨w, mem, same⟩ := covered p required
  exact missing w mem same

/-- Control: a checker that refuses one registered witness image does not satisfy the statement,
even if it accepts every other one. The witness list is the registry's, so a checker cannot
replace it by the images it accepts. -/
theorem imageCheckerSound_needs_every_witness {registry : VerifierRegistry}
    {target : Backend.LCB.Target} {claim : Certificate.ImageClaim} {accepts : ImageChecker}
    {e : VerifierEntry target} (registered : registry target = some e) {w : WitnessImage}
    (listed : w ∈ e.witnesses)
    (refused : accepts w.profile w.program.path w.core w.image = false) :
    ¬ ImageCheckerSoundAt registry target claim accepts := by
  intro ⟨e', registered', _, _, accepted, _⟩
  rw [registered] at registered'
  cases registered'
  have := (accepted w listed).2
  rw [refused] at this
  cases this

/-- Control: a checker that accepts nothing does not satisfy the statement (the registry lists a
witness image for each producer witness, so there is one to accept). -/
theorem imageCheckerSound_needs_acceptance {registry : VerifierRegistry}
    {target : Backend.LCB.Target} {claim : Certificate.ImageClaim} {accepts : ImageChecker}
    (none_accepted : ∀ profile path core exe, accepts profile path core exe = false) :
    ¬ ImageCheckerSoundAt registry target claim accepts := by
  intro sound
  obtain ⟨e, registered, _, covered, _⟩ := id sound
  obtain ⟨w, mem, _⟩ := covered ⟨.lcb, .checked, "tests/slice0/answer.con"⟩ (by simp [witnessPrograms])
  exact imageCheckerSound_needs_every_witness registered mem (none_accepted ..) sound

/-- What the statement gives an accepted image: among the rest, the readiness witness of
`ImageClaim.proposition`, an environment in which the image is ready to run. -/
theorem ImageCheckerSound.ready {target : Backend.LCB.Target} {claim : Certificate.ImageClaim}
    {accepts : ImageChecker} {e : VerifierEntry target} (registered : verifierRegistry target = some e)
    (sound : ImageCheckerSound target claim accepts)
    (profile : ImageTheorem.Profile) (h : profile.target = target)
    (n : NativeModels e.Env profile (e.referenceAt profile h)) (path : String) (core : Elab.Output)
    (exe : ByteArray) (anchored : e.policy.Anchors n) (accepted : accepts profile path core exe = true) :
    ∃ env, RunReady n exe env := by
  obtain ⟨e', registered', _, _, _, sound⟩ := sound
  rw [registered] at registered'
  cases registered'
  exact (sound profile h n path core exe anchored accepted).2.1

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
