import Concrete.Driver.Registry
import Concrete.Stages
import Concrete.Theorem
import Concrete.Native.Runner

/-!
# Theorems the wrong-compiler catalogue found missing (round 3)

Each `def … : Prop` below is the exact statement of a theorem that no module proves today and
that would stop the mutants named in its doc comment: under each of them, one of the mutant's
witnesses (recorded in `docs/slice0/WRONG_COMPILER.md`) is a counterexample, or, for a checker's
soundness theorem, the checker refuses the mutant's output. Each names the roadmap row it
belongs to. These are statements, not proofs: elaborating this file only checks that each
statement is well typed against the current definitions:

    lake env lean scripts/checks/compiler/wrong_compiler_gaps.lean

A statement whose subject does not exist yet (the image checker of R-0754, the spec's decided
SSA budget of R-0759) takes it as a parameter, and its doc comment says what the row supplies.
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

/-- **The default SSA work budget is the decided one** (R-0759: "each budget the slice-0
`Concrete.toml` pin enforces needs a decided rule"). `decided` is the default the
[2026-12-06 decision](../../../docs/decisions.md#decided-2026-12-06-ssa-work-ticks) fixes; the
statement becomes a theorem about the compiler once that value is a `ConcreteSpec` constant
outside the compiler's sources, which R-0759's budget rule supplies. Today the value is pinned
only by fixtures (`Concrete/Certificate.lean`), which is what stops R3.

Stops R3 (the default cut from 64,000,000 to 640,000): `ssaWorkOf` of a manifest without the key
is 640,000. -/
def DefaultBudgetIsDecided (decided : Nat) : Prop :=
  ∀ settings : ConcreteSpec.Project.Manifest.Settings,
    Driver.ssaWorkOf settings = settings.ssaWorkTicks.getD decided

/-- **Soundness of the final-image checker** (R-0754, done-when (1) and (3)). `accepts` is the
checker R-0754 supplies: it reads the published executable itself, independent of the producing
backend. If it accepts an image of the source `core` at `path`, on a target with a registered
native reference, then the image decodes and is correct for every native model over that
reference: every launch is prefix-safe and every run under readiness refines the source
(`ImageCorrect`, the image part of `ImageClaim.proposition` without its per-image readiness
witness, which R-0754 exhibits per witness image).

Stops, by the checker refusing the mutant's image (R-0757 counts "R-0754's image checker"):
N2, N5 and N7 (altered runtime bytes: a trap exits 133, a trap writes no line, an exit with 255
traps), V1, V2 and V6 (the LLVM component's return and trap words; the checker covers LLVM images
directly or through R-0754's whole-image equivalence) and N4 (the AMD64 frame, whose bytes the
checker decodes). -/
def ImageCheckerSound
    (accepts : (target : Backend.LCB.Target) → String → Elab.Output → ByteArray → Bool) : Prop :=
  ∀ (profile : ImageTheorem.Profile) (Env : Type) (reference : TargetReference Env profile.target)
    (n : NativeModels Env profile reference) (path : String) (core : Elab.Output) (exe : ByteArray),
    nativeReference profile.target = some ⟨Env, reference⟩ →
    accepts profile.target path core exe = true →
      (∃ decoded, reference.decode exe = some decoded) ∧
        ImageCorrect n admittedCoreSemantics path core exe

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
