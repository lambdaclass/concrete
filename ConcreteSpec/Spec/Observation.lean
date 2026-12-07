import ConcreteSpec.Spec.Slice1Semantics
import ConcreteSpec.Spec.Transition

/-!
# Part 7: observations

PROPOSED: not normative until the owner freezes Core (ROADMAP A2c). Part of `ConcreteSpec.Spec`;
see `ConcreteSpec/README.md`.
-/

namespace ConcreteSpec.Observe
open ConcreteSpec
open ConcreteSpec.Transition (Observation projectObservation trapStatus DiagnosticSite)

/-! ## Part 7. What the parent process observes (rows Q7.10, Q8.5; R4 F6)

The launcher of the hosted target turns the outcome of a run of slice 1 into what the parent
process observes (row Q7.10, R4 F6 "Startup and shutdown"):

* if a grant `main` asks for is not configured at launch, the launcher refuses to start, before
  `main` runs, with exit status 125;
* if `main` returns `code : u8`, the exit status is `code` and stderr is empty;
* if the run traps (an arithmetic trap, or an explicit `abort()`), the runtime writes one line
  naming the trap and its source location to descriptor 2 (OD101's content) and the exit status
  is 134.

These effects belong to the target, not to source code: no function gains a permission from them
(authority rule 12). A status of 134 alone does not tell a trap from `return 134`; the trap
line does, and the observation records which trap occurred.

A terminal is observed through the shared `Transition.projectObservation`, given a resolver from
Core sites to runtime diagnostic sites. A fuel-exhausted or stuck run has no observation.
-/

/-- The exit status of a refused start. -/
def startupStatus : UInt8 := 125

/-- The launcher's map from a run's outcome to the observation. `configured` says that every grant
`main` asks for was configured at launch; if not, `main` never runs. -/
def observe (resolve : Core.SiteId → Option DiagnosticSite) (configured : Bool) (o : Outcome) :
    Option Observation :=
  if configured then
    match o with
    | .done outcome => projectObservation resolve outcome
    | .stuck _ | .outOfFuel => none
  else some (.startupRefused startupStatus ByteArray.empty)

/-! ### Examples -/

/-- A run that exits with 42 is observed as status 42 with empty stderr. The slice-1 example
programs' observations are at the end of `Examples.lean`. -/
example (resolve : Core.SiteId → Option DiagnosticSite) :
    observe resolve true (.done (.returned 42)) = some (.returned 42 ByteArray.empty) := rfl

/-- A missing configured grant: status 125, whatever `main` would have done. -/
example (resolve : Core.SiteId → Option DiagnosticSite) (o : Outcome) :
    observe resolve false o = some (.startupRefused 125 ByteArray.empty) := rfl

/-- A trap prints its canonical line at its resolved site, with the trap status. -/
example :
    let site : DiagnosticSite := ⟨⟨3⟩, ⟨"main.con", 2, 9⟩⟩
    observe (fun _ => some site) true (.done (.trapped .overflow ⟨3⟩)) =
      some (.trapped trapStatus .overflow site
        "concrete: trap: overflow at main.con:2:9 (site 3)\n".toUTF8) := rfl

end ConcreteSpec.Observe

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- this module realizes the equation lemmas of its definitions, once, so every importer shares one realization.
-- One line per lemma family that any module uses; `eq_1` realizes every `eq_<n>`.
#guard_msgs (drop info) in #print axioms ConcreteSpec.Observe.observe.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Observe.startupStatus.eq_1
