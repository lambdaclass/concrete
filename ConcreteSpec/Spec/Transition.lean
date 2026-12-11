import ConcreteSpec.Spec.Ident
import ConcreteSpec.Spec.Outcome

/-!
# The shared source semantic interface

The vocabulary every execution judgment shares, from the source semantics of each slice to the
compiler's stage semantics: runtime diagnostic sites and terminal observations, process events,
the reflexive transitive closure `Steps` of a small-step relation, the `Semantics` record of
initial states, transitions and results, and trace prefixes.

A successful source terminal is a `SourceOutcome`: a bounded exit code (`Fin 256`) or a trap of a
kind at a site. `projectObservation` is the one map from a source terminal to the observation the
hosted process shows: an ordinary return has empty stderr, and a trap resolves its site and
prints the canonical line `renderTrapLine` with the trap status `trapStatus`. Every source
semantics and the compiler's Core observation project through it, so an ordinary exit with
status 134 and a trap stay distinct (`projectObservation_returned_ne_trapped`).

This module is a leaf of the specification: it imports only identifiers and trap kinds.
-/

namespace ConcreteSpec.Transition

open ConcreteSpec.Core (SiteId TrapKind)

/-- Source path and 1-based line and column reported by the runtime diagnostic boundary. -/
structure DiagnosticLocation where
  path : String
  line : Nat
  col : Nat
  deriving DecidableEq, Repr

/-- The diagnostic identity carried by the runtime. Source byte ranges belong to provenance. -/
structure DiagnosticSite where
  id : SiteId
  location : DiagnosticLocation
  deriving DecidableEq, Repr

/-- Terminal observations preserve the distinction between normal exit and a runtime trap. -/
inductive Observation where
  | returned (status : UInt8) (stderr : ByteArray)
  | trapped (status : UInt8) (kind : TrapKind) (site : DiagnosticSite)
      (stderr : ByteArray)
  | startupRefused (status : UInt8) (stderr : ByteArray)
  /-- A physical lifetime could not reserve backing in any target address space. -/
  | resourceExhausted

/-- Stderr is observable on every profile. The extension carries additional
events, including the grant and operation information used by its authority judgment. -/
inductive ProcessEvent (Extension : Type) where
  | stderr (byte : UInt8)
  | effect (event : Extension)

abbrev Event := ProcessEvent Empty

def Observation.stderr : Observation → ByteArray
  | .returned _ bytes | .trapped _ _ _ bytes | .startupRefused _ bytes => bytes
  | .resourceExhausted => ByteArray.empty

def stderrBytes {E : Type} (events : List (ProcessEvent E)) : List UInt8 :=
  events.filterMap fun
    | .stderr byte => some byte
    | .effect _ => none

/-- Reflexive transitive closure of a small-step relation, including the empty path. -/
inductive Steps {S : Type} (step : S → S → Prop) : S → S → Prop where
  | nil (s : S) : Steps step s s
  | cons {a b c : S} : step a b → Steps step b c → Steps step a c

/-- All execution judgments use the same initial states and transitions. States carry the
cumulative visible trace. Terminal states have no successors. -/
structure Semantics (A : Type) (E : Type := Empty) where
  State : Type
  initial : A → State → Prop
  initialized : ∀ a, ∃ q, initial a q
  step : A → State → State → Prop
  result : A → State → Observation → Prop
  terminal : ∀ a q o, result a q o → ∀ q', ¬ step a q q'
  safe : A → State → Prop
  trace : A → State → List (ProcessEvent E)
  permitted : A → ProcessEvent E → Prop
  resultTrace : ∀ a q o, result a q o → stderrBytes (trace a q) = o.stderr.data.toList
  traceGrows : ∀ a q q', step a q q' → ∃ suffix, trace a q ++ suffix = trace a q'

def Semantics.onInput {A B E : Type} (s : Semantics A E) (f : B → A) : Semantics B E where
  State := s.State
  initial b := s.initial (f b)
  initialized b := s.initialized (f b)
  step b := s.step (f b)
  result b := s.result (f b)
  terminal b := s.terminal (f b)
  safe b := s.safe (f b)
  trace b := s.trace (f b)
  permitted b := s.permitted (f b)
  resultTrace b := s.resultTrace (f b)
  traceGrows b := s.traceGrows (f b)

def Semantics.finite {A E : Type} (s : Semantics A E) (a : A) (q : s.State) : Prop :=
  ∃ start, s.initial a start ∧ Steps (s.step a) start q

def Semantics.observes {A E : Type} (s : Semantics A E) (a : A) (o : Observation) : Prop :=
  ∃ q, s.finite a q ∧ s.result a q o

def Semantics.diverges {A E : Type} (s : Semantics A E) (a : A) (run : Nat → s.State) : Prop :=
  s.initial a (run 0) ∧ ∀ i, s.step a (run i) (run (i + 1))

def Semantics.stuck {A E : Type} (s : Semantics A E) (a : A) (q : s.State) : Prop :=
  s.finite a q ∧ (∀ next, ¬ s.step a q next) ∧ (∀ o, ¬ s.result a q o)

def TracePrefix {E : Type} (left right : List E) : Prop := ∃ suffix, left ++ suffix = right

/-- Equality of the projected traces of two infinite executions, allowing different timings. -/
def SameInfiniteTrace {E : Type} (left right : Nat → List E) : Prop :=
  ∀ events, (∃ i, TracePrefix events (left i)) ↔ (∃ j, TracePrefix events (right j))

theorem Steps.append {S : Type} {step : S → S → Prop} {a b c : S}
    (left : Steps step a b) (right : Steps step b c) : Steps step a c := by
  induction left with
  | nil => exact right
  | cons h _ ih => exact .cons h (ih right)

/-- `Steps` is transitive (`Steps.append`). -/
theorem Steps.trans {S : Type} {step : S → S → Prop} {a b c : S}
    (left : Steps step a b) (right : Steps step b c) : Steps step a c :=
  left.append right

/-- One step is a path. -/
theorem Steps.single {S : Type} {step : S → S → Prop} {a b : S} (h : step a b) : Steps step a b :=
  .cons h (.nil b)

/-- A path that is extended by one final step. -/
theorem Steps.snoc {S : Type} {step : S → S → Prop} {a b c : S}
    (left : Steps step a b) (h : step b c) : Steps step a c :=
  left.append (.single h)

def Observation.events (o : Observation) : List Event :=
  o.stderr.data.toList.map ProcessEvent.stderr

theorem Observation.stderr_events (o : Observation) : stderrBytes o.events = o.stderr.data.toList := by
  unfold Observation.events
  generalize o.stderr.data.toList = bytes
  induction bytes with
  | nil => rfl
  | cons b rest ih => simp [stderrBytes] at ih ⊢; exact ih

/-! ## Source terminals and their observation -/

/-- Render the canonical newline-terminated runtime trap diagnostic line from a resolved
diagnostic site. -/
def renderTrapLine (kind : TrapKind) (site : DiagnosticSite) : String :=
  s!"concrete: trap: {kind.name} at {site.location.path}:{site.location.line}:{site.location.col} (site {site.id.id})\n"

/-- The process status of every trap. An ordinary return may carry the same status; the
observation keeps the two apart by its constructor and stderr. -/
def trapStatus : UInt8 := 134

/-- A successful source terminal: the program returned a bounded exit code, or it trapped with a
kind at a site. `Site` is the site type of the semantics: a Core `SiteId`, or a located source
site. Stuck states and fuel exhaustion are not terminals. -/
inductive SourceOutcome (Site : Type) where
  | returned : Fin 256 → SourceOutcome Site
  | trapped : TrapKind → Site → SourceOutcome Site
  deriving DecidableEq, Repr

/-- Relabel the sites of a terminal. -/
def SourceOutcome.mapSite {Site Site' : Type} (f : Site → Site') : SourceOutcome Site → SourceOutcome Site'
  | .returned code => .returned code
  | .trapped kind site => .trapped kind (f site)

/-- The observation of a source terminal, given a resolver from the semantics' sites to runtime
diagnostic sites. An ordinary return has empty stderr; a trap whose site resolves prints the
canonical line. A trap whose site does not resolve has no observation. -/
def projectObservation {Site : Type} (resolve : Site → Option DiagnosticSite) :
    SourceOutcome Site → Option Observation
  | .returned code => some (.returned (UInt8.ofNat code.val) ByteArray.empty)
  | .trapped kind site => (resolve site).map fun resolved =>
      .trapped trapStatus kind resolved (renderTrapLine kind resolved).toUTF8

theorem projectObservation_mapSite {Site Site' : Type} (resolve : Site' → Option DiagnosticSite)
    (f : Site → Site') (outcome : SourceOutcome Site) :
    projectObservation resolve (outcome.mapSite f) = projectObservation (resolve ∘ f) outcome := by
  cases outcome <;> rfl

/-- An ordinary return, of any code including 134, and a trap never project to the same
observation. -/
theorem projectObservation_returned_ne_trapped {Site : Type} (resolve : Site → Option DiagnosticSite)
    (code : Fin 256) (kind : TrapKind) (site : Site) {o : Observation}
    (returned : projectObservation resolve (.returned code) = some o) :
    projectObservation resolve (.trapped kind site) ≠ some o := by
  intro trapped
  simp only [projectObservation, Option.some.injEq] at returned
  subst returned
  simp only [projectObservation, Option.map_eq_some_iff] at trapped
  obtain ⟨_, _, impossible⟩ := trapped
  cases impossible

/-- An ordinary return prints nothing on stderr. -/
theorem projectObservation_returned {Site : Type} (resolve : Site → Option DiagnosticSite)
    (code : Fin 256) :
    projectObservation resolve (.returned code) = some (.returned (UInt8.ofNat code.val) ByteArray.empty) :=
  rfl

/-- Ordinary 134 has the trap status but empty stderr, and it differs from an overflow trap and
from an explicit abort at any site. -/
example {Site : Type} (resolve : Site → Option DiagnosticSite) (site : Site) :
    projectObservation resolve (.returned 134) = some (.returned trapStatus ByteArray.empty) ∧
    projectObservation resolve (.trapped .overflow site) ≠ projectObservation resolve (.returned 134) ∧
    projectObservation resolve (.trapped .abort site) ≠ projectObservation resolve (.returned 134) :=
  ⟨rfl, projectObservation_returned_ne_trapped resolve 134 .overflow site rfl,
    projectObservation_returned_ne_trapped resolve 134 .abort site rfl⟩

/-- A trap prints its canonical line on stderr. -/
example :
    let site : DiagnosticSite := ⟨⟨3⟩, ⟨"main.con", 2, 9⟩⟩
    projectObservation (fun _ : Unit => some site) (.trapped .overflow ()) =
      some (.trapped 134 .overflow site "concrete: trap: overflow at main.con:2:9 (site 3)\n".toUTF8) := by
  rfl

end ConcreteSpec.Transition

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh).
#guard_msgs (drop info) in #print axioms ConcreteSpec.Transition.TracePrefix.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Transition.projectObservation.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Transition.projectObservation.eq_2
#guard_msgs (drop info) in #print axioms ConcreteSpec.Transition.trapStatus.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Transition.SourceOutcome.mapSite.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Transition.SourceOutcome.mapSite.eq_2
#guard_msgs (drop info) in #print axioms ConcreteSpec.Transition.renderTrapLine.eq_1
