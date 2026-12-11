import ConcreteSpec.StageInterface
import ConcreteSpec.Spec.SliceGrammar
import ConcreteSpec.Spec.Slice1SourceSemantics
import ConcreteSpec.Surface1
import ConcreteSpec.Surface1Elaboration
import Concrete.Lex
import Concrete.Parse
import Concrete.IntegratedCore

/-! Controls for Slice 1 execution (brief-v2 step 6).

Every program here comes from bytes through the registered route: the certified lexer
`Lex.lexStream`, the registered `sliceParser sliceOne` and the registered elaborator
`IntegratedCore.elaborate sliceOne`, which decodes the written `Surface1.SourceProgram`. The source
evaluator `Slice1Source.run` runs that program; Core runs its registered preparation
(`Surface1.elaborate`, the erasure of `prepareSurface1`). Expected terminals are written
independently: byte offsets, 1-based lines and 1-based byte columns of the source text, and the
Core position of the trapping statement. -/

namespace ConcreteChecks.StageInterfaces.Frontend.Slice1Execution

open Concrete
open ConcreteSpec ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan
open ConcreteSpec.StageInterface ConcreteSpec.StageGrammar

private def mkSource (bytes : ByteArray) : Source :=
  ⟨Project.singleton mainSourcePath (SourceText.ofBytes bytes.data.toList), ⟨0⟩, sliceOne⟩

private def decodeWith (parse : ParserView →
    Nat × Option (Except ParseRefusal (Parsed (earlySharedGrammar.value earlySharedGrammar.start))))
    (bytes : ByteArray) : Option Surface1.SourceProgram :=
  match Lex.lexStream (mkSource bytes) with
  | .error _ => none
  | .ok stream =>
    match (parse stream.parserView).2 with
    | some (.ok out) =>
      match IntegratedCore.elaborate sliceOne out with
      | .ok (.pending _ (.one program) _) => some program
      | _ => none
    | _ => none

/-- A process result, compared by its status, stdout length and stderr bytes. -/
abbrev ProcessSummary := Nat × Nat × List UInt8

private def processSummary : Option Surface1.ProcessResult → Option ProcessSummary
  | some r => some (r.status, r.stdout.size, r.stderr.data.toList)
  | none => none

/-- What one execution of a written program gives: the source result, the Core outcome, the
elaboration's site table, and the process results of a configured and of an unconfigured launch. -/
structure Execution where
  source : Slice1Source.Result
  core : ConcreteSpec.Outcome
  sites : List (SiteId × Surface0.Span)
  configured : Option ProcessSummary
  unconfigured : Option ProcessSummary
  deriving DecidableEq

private def executeWith (parse : ParserView →
    Nat × Option (Except ParseRefusal (Parsed (earlySharedGrammar.value earlySharedGrammar.start))))
    (bytes : ByteArray) : Option Execution := do
  let program ← decodeWith parse bytes
  let out ← Surface1.elaborate program
  let core := run out.core (out.core.body.length + 1)
  let launch (configured : Bool) := processSummary <|
    (Observe.observe (out.resolveSite mainSourcePath) configured core).bind
      Surface1.ProcessResult.ofObservation
  return ⟨Slice1Source.run program, core, out.sites, launch true, launch false⟩

/-- The registered Slice 1 front end through execution. -/
def execute (bytes : ByteArray) : Option Execution :=
  executeWith (sliceParser sliceOne).run bytes

private theorem execute_eq_sparse (bytes : ByteArray) :
    execute bytes = executeWith Parse.KernelEval.runEarlySparse bytes := by
  have hrun : (sliceParser sliceOne).run = Parse.KernelEval.runEarlySparse :=
    funext (Parse.KernelEval.sliceParser_run_eq_sparse_for sliceOne)
  unfold execute
  rw [hrun]

/-- A location on line 1 of a one-line source. -/
private def at_ (start stop : Nat) : Surface0.Span := ⟨start, stop, 1, start + 1, ⟨0⟩⟩

/-- The canonical trap line, as bytes. -/
private def trapLine (kind : String) (line column site : Nat) : List UInt8 :=
  s!"concrete: trap: {kind} at {mainSourcePath.render.text}:{line}:{column} (site {site})\n".toUTF8.data.toList

/-- Ordinary 134: a return of 134 has the trap status, but it is a return with empty stderr. -/
theorem ordinary_134 :
    execute "fn main() -> u8 { return 134; }".toUTF8 =
      some ⟨.done (.returned 134), .done (.returned 134), [],
        some (134, 0, []), some (125, 0, [])⟩ := by
  rw [execute_eq_sparse]; decide +kernel

/-- `(1 + 2) + (200 + 56)`: both compound operands are materialized in written order, so the
right operand's addition is the statement at Core position 1. Source and Core trap at the same
written operator, the `+` at byte 45. -/
theorem nested_right_overflow :
    execute "fn main() -> u8 { let x: u8 = (1 + 2) + (200 + 56); return x; }".toUTF8 =
      some ⟨.done (.trapped .overflow (at_ 45 46)), .done (.trapped .overflow ⟨1⟩),
        [(⟨0⟩, at_ 33 34), (⟨1⟩, at_ 45 46), (⟨2⟩, at_ 38 39)],
        some (134, 0, trapLine "overflow" 1 46 1), some (125, 0, [])⟩ := by
  rw [execute_eq_sparse]; decide +kernel

/-- The other order, `(200 + 56) + (1 + 2)`: the left operand's addition traps first, at Core
position 0 and its written operator at byte 35. -/
theorem nested_left_overflow :
    execute "fn main() -> u8 { let x: u8 = (200 + 56) + (1 + 2); return x; }".toUTF8 =
      some ⟨.done (.trapped .overflow (at_ 35 36)), .done (.trapped .overflow ⟨0⟩),
        [(⟨0⟩, at_ 35 36), (⟨1⟩, at_ 46 47), (⟨2⟩, at_ 41 42)],
        some (134, 0, trapLine "overflow" 1 36 0), some (125, 0, [])⟩ := by
  rw [execute_eq_sparse]; decide +kernel

/-- `1 + (255 + 1)`: the atomic left operand is materialized before the compound right one, at
Core position 0, so the inner addition is at position 1. -/
theorem atomic_left_overflow :
    execute "fn main() -> u8 { let x: u8 = 1 + (255 + 1); return x; }".toUTF8 =
      some ⟨.done (.trapped .overflow (at_ 39 40)), .done (.trapped .overflow ⟨1⟩),
        [(⟨1⟩, at_ 39 40), (⟨2⟩, at_ 32 33)],
        some (134, 0, trapLine "overflow" 1 40 1), some (125, 0, [])⟩ := by
  rw [execute_eq_sparse]; decide +kernel

/-- `(255 + 1) + 1`: the compound left operand traps at Core position 0. -/
theorem compound_left_overflow :
    execute "fn main() -> u8 { let x: u8 = (255 + 1) + 1; return x; }".toUTF8 =
      some ⟨.done (.trapped .overflow (at_ 35 36)), .done (.trapped .overflow ⟨0⟩),
        [(⟨0⟩, at_ 35 36), (⟨1⟩, at_ 40 41)],
        some (134, 0, trapLine "overflow" 1 36 0), some (125, 0, [])⟩ := by
  rw [execute_eq_sparse]; decide +kernel

/-- `consume-abort`: the struct is consumed, then `abort()` traps at its written call (line 2,
column 55) and at the abort's Core site, position 2. -/
theorem consume_abort :
    execute "struct S {}\nfn main() -> u8 { let s: S = S {}; let S {} = move s; abort(); }".toUTF8 =
      some ⟨.done (.trapped .abort ⟨66, 71, 2, 55, ⟨0⟩⟩), .done (.trapped .abort ⟨2⟩),
        [(⟨2⟩, ⟨66, 71, 2, 55, ⟨0⟩⟩)],
        some (134, 0, trapLine "abort" 2 55 2), some (125, 0, [])⟩ := by
  rw [execute_eq_sparse]; decide +kernel

/-- The overflow site is the trapping statement's position, not any addition's: the outer
addition of `(1 + 2) + (200 + 56)` (Core site 2) resolves to a different written operator, so
an outcome at that site does not agree with the source. -/
example :
    (match execute "fn main() -> u8 { let x: u8 = (1 + 2) + (200 + 56); return x; }".toUTF8 with
     | some ⟨.done (.trapped _ span), _, sites, _, _⟩ => decide (sites.lookup ⟨2⟩ ≠ some span)
     | _ => false) = true := by
  rw [execute_eq_sparse]; decide +kernel

end ConcreteChecks.StageInterfaces.Frontend.Slice1Execution
