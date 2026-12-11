import Concrete.Parse
import Concrete.Slice0EndToEnd
import ConcreteChecks.KernelRefl

/-!
Non-vacuity of `Concrete.Slice0EndToEnd.registered_refines`.

The source `fn main() -> u8 { return 20 + 22; }` runs through both routes of the
reference registry bundle of the Slice 0 pipeline on an LCB profile. The lexer and the stages
after the parser are evaluated by the kernel. The parser run comes from the certified
sparse engine through `parserEntry_run_of_sparse`. The end-to-end theorem then applies
to the exact emitted LCB output. Source determinism (`Slice0Source.observes_iff`) and the
kernel-evaluated source run turn its refinement into a concrete guarantee: every
terminating LCB execution of either output returns 42 with empty stderr.
-/

namespace ConcreteChecks.StageInterfaces.Slice0EndToEnd

open Concrete Concrete.Contracts ConcreteSpec.Transition Concrete.Interfaces
open ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan ConcreteSpec.StageInterface
open ConcreteSpec.StageGrammar

def source : Source :=
  ⟨Project.singleton mainSourcePath
    (SourceText.ofBytes "fn main() -> u8 { return 20 + 22; }".toUTF8.toList), ⟨0⟩, slice0⟩

abbrev profile : Profile := Concrete.Slice0EndToEnd.LCBProfile .aarch64Macos 8 4096 1000000

abbrev passes : Passes slice0 profile := Concrete.Slice0EndToEnd.passes profile

universe u v in
private theorem ok_of_isSome {ε : Type u} {α : Type v} {x : Except ε α} (h : x.toOption.isSome = true) :
    x = .ok (x.toOption.get h) := by
  cases x with
  | error _ => cases h
  | ok _ => rfl

private theorem some_ok_of_isSome {ε α : Type} {x : Option (Except ε α)}
    (h : (x.bind (·.toOption)).isSome = true) :
    x = some (.ok ((x.bind (·.toOption)).get h)) := by
  cases x with
  | none => cases h
  | some result =>
    cases result with
    | error _ => cases h
    | ok _ => rfl

private theorem run_next {A R B C : Type} (stage : Stage A R B) (rest : Pipeline B C) (x : A) {y : B}
    (h : stage.run x = .ok y) : (Pipeline.next stage rest).run x = rest.run y := by
  simp only [Pipeline.run, h]

private theorem lexed : (Concrete.Lex.lexStream source).toOption.isSome = true := by
  decide +kernel

def stream : TokenStream := (Concrete.Lex.lexStream source).toOption.get lexed

private theorem parsedSparse :
    ((Concrete.Parse.KernelEval.runEarlySparse stream.parserView).2.bind (·.toOption)).isSome = true := by
  decide +kernel

def ast : Parsed ((sliceGrammar slice0).value (sliceGrammar slice0).start) :=
  ((Concrete.Parse.KernelEval.runEarlySparse stream.parserView).2.bind (·.toOption)).get parsedSparse

private theorem lexRun : (registry passes).lexer.run source = .ok stream := ok_of_isSome lexed

private theorem parseRun : (registry passes).parser.run stream = .ok ast :=
  Concrete.Parse.KernelEval.parserEntry_run_of_sparse (some_ok_of_isSome parsedSparse)

set_option maxRecDepth 8192 in
private theorem compiled (route : Route) :
    ((Registry.pipeline passes route).run source).toOption.isSome = true := by
  change ((Pipeline.next (registry passes).lexer (.next (registry passes).parser _)).run
    source).toOption.isSome = true
  rw [run_next _ _ _ lexRun, run_next _ _ _ parseRun]
  cases route <;> decide +kernel

/-- The exact LCB output of the registered route. -/
def output (route : Route) : LCBInput profile :=
  ((Registry.pipeline passes route).run source).toOption.get (compiled route)

theorem ran (route : Route) : (Registry.pipeline passes route).run source = .ok (output route) :=
  ok_of_isSome (compiled route)

/-- The end-to-end theorem on the exact registered run of both routes. -/
theorem refines (route : Route) :
    ∃ stream ast tree program,
      (registry passes).lexer.run source = .ok stream ∧ Lexes source stream ∧
      (registry passes).parser.run stream = .ok ast ∧
      ParsesWith (sliceParser slice0) stream.parserView ast ∧
      cast (sliceGrammarStartShape slice0) ast.tree = .inl tree ∧
      Concrete.Elab.surfaceProgram tree = some program ∧
      Concrete.Slice0EndToEnd.SourceLCBRefines source.project program (output route) :=
  Concrete.Slice0EndToEnd.registered_refines route (ran route)

/-- The decoded source program evaluates to 42 under the source semantics. -/
private theorem answer :
    (match cast (sliceGrammarStartShape slice0) ast.tree with
      | .inl tree => (Concrete.Elab.surfaceProgram tree).map fun program =>
          match ConcreteSpec.Slice0Source.eval program with
          | .ok 42 => true
          | _ => false
      | .inr _ => none) = some true := by
  decide +kernel

/-- Every terminating LCB execution of either registered output returns 42 with empty
stderr, as the refinement transports it to the source run. -/
theorem returns42 (route : Route) {q} {o : ConcreteSpec.Transition.Observation}
    (reached : (LCBInput.Execution (sliceLanguage slice0).operands.Event source.project).finite
      (output route) q)
    (finished : (LCBInput.Execution (sliceLanguage slice0).operands.Event source.project).result
      (output route) q o) :
    o = .returned 42 ByteArray.empty := by
  obtain ⟨stream', ast', tree, program, lexedRun, _, parsedRun, _, shape, decoded, safe, refinement⟩ :=
    refines route
  cases Except.ok.inj (lexedRun.symm.trans lexRun)
  cases Except.ok.inj (parsedRun.symm.trans parseRun)
  obtain ⟨terminating, _, _⟩ := refinement safe
  obtain ⟨p, sourceReached, sourceFinished, _⟩ := terminating q o reached finished
  have observed := ConcreteSpec.Slice0Source.observes_iff.mp ⟨p, sourceReached, sourceFinished⟩
  have evaluated := answer
  rw [shape] at evaluated
  dsimp only at evaluated
  rw [decoded] at evaluated
  dsimp only [Option.map] at evaluated
  cases result : ConcreteSpec.Slice0Source.eval program with
  | error _ => rw [result] at evaluated; cases evaluated
  | ok value =>
    rw [result] at evaluated observed
    by_cases is42 : value = 42
    · subst is42
      change some (.returned 42 ByteArray.empty) = some o at observed
      exact (Option.some.inj observed).symm
    · revert evaluated
      split
      · rename_i same; cases same; exact absurd rfl is42
      · intro h; cases h

end ConcreteChecks.StageInterfaces.Slice0EndToEnd
