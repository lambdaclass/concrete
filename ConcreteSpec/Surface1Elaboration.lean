import ConcreteSpec.StageInterface
import ConcreteSpec.Surface1
import ConcreteSpec.Spec.Observation

/-!
# Slice 1 elaboration: the erasure of registered preparation

`elaborate` is the location erasure of `StageInterface.SurfacePreparation.prepareSurface1`: the
prepared straight-line program read as a Core program, with its trap sites and the operation
location of each Core statement retained for observation. `elaborateChecked` keeps the registered
refusal; `elaborate` erases it. There is no second traversal: names are resolved, operands
materialized and sites numbered once, by preparation. Typing, read modes, ownership, literal range
and arithmetic evidence are Core's (`check`).
-/

namespace ConcreteSpec.Surface1
open Surface0 (Span Lexes)
open Core (SiteId SourcePath)
open StageInterface (StraightProgram AdmissionView RefusalCause)

structure Elaborated where
  core : Program
  /-- The trap sites, in order: each checked addition and the abort, by Core position. -/
  sites : List (SiteId × Span)
  /-- The written operation of each emitted Core statement, in execution order. -/
  origins : List Span

/-- The location erasure of a prepared program. A site is the Core position of its statement
(`StraightProgram.trapSites`), the slot its written syntax assigns. -/
def Elaborated.ofPrepared (p : StraightProgram) : Elaborated :=
  ⟨(AdmissionView.one p).program, p.trapSites.map fun (position, span) => (⟨position⟩, span),
    p.bindings.map (·.operationSpan)⟩

/-- Registered preparation, read as a Core program. -/
def elaborateChecked (src : SourceProgram) : Except RefusalCause Elaborated :=
  (StageInterface.SurfacePreparation.prepareSurface1 src).map Elaborated.ofPrepared

def elaborate (src : SourceProgram) : Option Elaborated :=
  (elaborateChecked src).toOption

/-- Q8.2, OD62, OD84 and OD138. The resolved source must end at return or at builtin abort.
The Core checker checks nominal identity, scope-wide use, ownership and arithmetic evidence. -/
def SourcePermitted (src : SourceProgram) : Prop :=
  ((elaborate src).map (fun out => check out.core)).getD false = true

instance (src : SourceProgram) : Decidable (SourcePermitted src) :=
  inferInstanceAs (Decidable (_ = true))

/-- Admission of bytes to the wider Core. The lexical and payload derivations are independent of
the compiler. Checked tests ownership, nominal types and evidence using declarative Core rules. -/
def Admitted (bytes : ByteArray) (out : Elaborated) : Prop :=
  (∃ tokens ast, Lexes bytes tokens ∧ Derives tokens ast ∧ elaborate ast = some out) ∧
    Checked out.core

/-- The final call in a derivation of these bytes supplies the reported abort span. -/
def WrittenAbort (bytes : ByteArray) (out : Elaborated) (span : Span) : Prop :=
  ∃ tokens ast, Lexes bytes tokens ∧ Derives tokens ast ∧ elaborate ast = some out ∧
    ∃ statement, ast.body.getLast? = some (.call "abort" span statement)

/-- The host observation has the process status and byte streams. The path is the admitted
project-relative source path supplied at the observation boundary. -/
structure ProcessResult where
  status : Nat
  stdout : ByteArray
  stderr : ByteArray

/-- Resolve a Core site through the elaboration's site table: the written location of its
operation in the admitted source path. -/
def Elaborated.resolveSite (path : SourcePath) (out : Elaborated) (site : SiteId) :
    Option Transition.DiagnosticSite :=
  (out.sites.lookup site).map fun span => ⟨site, ⟨path.render.text, span.line, span.column⟩⟩

/-- The process result of an observation: its status and stderr; nothing is written to stdout. -/
def ProcessResult.ofObservation : Transition.Observation → Option ProcessResult
  | .returned status stderr | .trapped status _ _ stderr | .startupRefused status stderr =>
    some ⟨status.toNat, ByteArray.empty, stderr⟩
  | .resourceExhausted => none

/-- The process result of a Core outcome: the canonical observation (`Observe.observe`) at the
elaboration's resolved sites. -/
def processResult (path : SourcePath) (out : Elaborated) (o : Outcome) : Option ProcessResult :=
  (Observe.observe (out.resolveSite path) true o).bind ProcessResult.ofObservation

end ConcreteSpec.Surface1

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh).
#guard_msgs (drop info) in #print axioms ConcreteSpec.Surface1.SourcePermitted.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Surface1.processResult.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Surface1.Elaborated.resolveSite.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Surface1.ProcessResult.ofObservation.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Surface1.Elaborated.ofPrepared.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Surface1.elaborateChecked.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Surface1.elaborate.eq_1
