import ConcreteSpec.Spec.Slice1Semantics

/-!
# Part 7: observations

PROPOSED: not normative until the owner freezes Core (ROADMAP A2c). Part of `ConcreteSpec.Spec`;
see `ConcreteSpec/README.md`.
-/

namespace ConcreteSpec.Observe
open ConcreteSpec

/-! ## Part 7. What the parent process observes (rows Q7.10, Q8.5; R4 F6)

The launcher of the hosted target turns the outcome of a run of slice 1 into what the parent
process observes (row Q7.10, R4 F6 "Startup and shutdown"):

* if a grant `main` asks for is not configured at launch, the launcher refuses to start, before
  `main` runs, with exit status 125;
* if `main` returns `code : u8`, the exit status is `code`;
* if the run traps, the runtime writes one line naming the trap and its source location to
  descriptor 2 (OD101's content) and the exit status is 134.

These effects belong to the target, not to source code: no function gains a permission from them
(authority rule 12). A status of 134 alone does not tell a trap from `return 134`; the trap
message does, and the observation records which trap occurred.

Surface1 supplies the written source position and exact descriptor-2 bytes for abort.
A fuel-exhausted or stuck run has no observation.
-/

/-- What the parent process observes. -/
inductive Observation where
  /-- A configured grant was missing: the launcher refused to start, before `main`. -/
  | startupRefused
  /-- `main` returned `code`. -/
  | exited (code : Nat)
  /-- The run trapped with `k`; the runtime wrote `k`'s message to descriptor 2. -/
  | trapped (k : Trap)
  | aborted (site : Core.SiteId)
  deriving DecidableEq, Repr

/-- The exit status (Q7.10): 125 for a refused start, the returned code, or 134 for a trap. -/
def Observation.status : Observation → Nat
  | .startupRefused => 125
  | .exited code => code
  | .trapped _ | .aborted _ => 134

/-- The launcher's map from a run's outcome to the observation. `configured` says that every grant
`main` asks for was configured at launch; if not, `main` never runs. -/
def observe (configured : Bool) (o : Outcome) : Option Observation :=
  if configured then
    match o with
    | .exit code => some (.exited code)
    | .trap k => some (.trapped k)
    | .aborted site => some (.aborted site)
    | .stuck _ => none
    | .outOfFuel => none
  else some .startupRefused

/-! ### Examples -/

/-- A run that exits with 42 is observed as status 42. The slice-1 example programs' observations
are at the end of `Examples.lean`. -/
example : (observe true (.exit 42)).map Observation.status = some 42 := rfl

example : (Observation.trapped .arithmeticOverflow).status = 134 := rfl

/-- A missing configured grant: status 125, whatever `main` would have done. -/
example : (observe false (.exit 42)).map Observation.status = some 125 := rfl

/-- The status of a trap and of `return 134` agree; the observations do not. -/
example : (Observation.trapped .arithmeticOverflow).status = (Observation.exited 134).status ∧
    Observation.trapped .arithmeticOverflow ≠ .exited 134 := by decide

end ConcreteSpec.Observe

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- this module realizes the equation lemmas of its definitions, once, so every importer shares one realization.
-- One line per lemma family that any module uses; `eq_1` realizes every `eq_<n>`.
#guard_msgs (drop info) in #print axioms ConcreteSpec.Observe.Observation.status.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Observe.observe.eq_1
