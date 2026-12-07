import ConcreteSpec.Spec.Outcome
import ConcreteSpec.Spec.Transition
import ConcreteSpec.Spec.Ident
import ConcreteSpec.Spec.Basics
import ConcreteSpec.Proofs.Slice1
import ConcreteSpec.Spec.Observation
import ConcreteSpec.Spec.Slice1Ownership
import ConcreteSpec.Spec.Slice1Semantics
import ConcreteSpec.Spec.Slice1Syntax

/-!
# Part 7: `checked_observation`

PROPOSED: not normative until the owner freezes Core (ROADMAP A2c). See `ConcreteSpec/README.md`.
-/

namespace ConcreteSpec.Observe
open ConcreteSpec
open ConcreteSpec.Transition (Observation DiagnosticSite trapStatus renderTrapLine)

/-- **What a checked program shows its parent.** With any fuel, the run of a checked slice-1
program either has not ended yet, or it returned a code and the parent observes that status with
empty stderr, or it reached its written abort and the parent observes the trap status with the
abort's canonical line at the resolved site. It is never stuck and never traps implicitly. -/
theorem checked_observation {p : Program} (h : Checked p) (n : Nat)
    (resolve : Core.SiteId → Option DiagnosticSite) :
    run p n = .outOfFuel ∨
      (∃ c : Fin 256, run p n = .done (.returned c) ∧
        observe resolve true (run p n) = some (.returned (UInt8.ofNat c.val) ByteArray.empty)) ∨
      ∃ site, p.ending = .abort site ∧ run p n = .done (.trapped .abort site) ∧
        observe resolve true (run p n) = (resolve site).map fun resolved =>
          .trapped trapStatus .abort resolved (renderTrapLine .abort resolved).toUTF8 := by
  cases ho : run p n with
  | outOfFuel => exact .inl rfl
  | done out =>
    cases out with
    | returned c => exact .inr (.inl ⟨c, rfl, rfl⟩)
    | trapped kind site =>
      rcases runBody_trap_kind ho with rfl | ⟨k, rfl⟩
      · exact .inr (.inr ⟨site, runBody_abort_site ho, rfl, rfl⟩)
      · exact absurd ho (checked_no_implicit_traps h n k site)
  | stuck w => exact absurd ho (checked_never_stuck h n w)

/-- With enough fuel (one unit per statement and one for `return`), a checked program's run ends:
it returns a code, observed with empty stderr, or reaches its written abort. -/
theorem checked_terminal {p : Program} (h : Checked p) :
    (∃ c : Fin 256, run p (p.body.length + 1) = .done (.returned c)) ∨
      ∃ site, p.ending = .abort site ∧ run p (p.body.length + 1) = .done (.trapped .abort site) := by
  rcases checked_observation h (p.body.length + 1) (fun _ => none) with hf | ⟨c, hc, _⟩ | ⟨s, hs, hr, _⟩
  · exact absurd hf (runBody_enough p.body 0 [])
  · exact .inl ⟨c, hc⟩
  · exact .inr ⟨s, hs, hr⟩

/-- A refused start never runs `main`: the observation does not depend on the run. -/
theorem refused_start (resolve : Core.SiteId → Option DiagnosticSite) (o : Outcome) :
    observe resolve false o = some (.startupRefused startupStatus ByteArray.empty) := rfl

end ConcreteSpec.Observe
