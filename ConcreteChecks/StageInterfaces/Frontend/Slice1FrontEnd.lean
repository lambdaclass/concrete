import ConcreteSpec.Proofs.Ident
import ConcreteSpec.Surface1
import Concrete.Lex
import Concrete.Lex.StreamProofs
import Concrete.Parse
import Concrete.IntegratedCore

/-! The registered Slice 1 front end on a source text, for the kernel-checked conformance controls.

`frontEnd` reads a text's bytes as `src/main.con` through the registered route: the certified lexer
`Lex.lexStream`, the registered parser `sliceParser sliceOne` and the registered elaborator
`IntegratedCore.elaborate sliceOne`, which yields the source program. `frontEnd_sound` ties every
program it yields to the specification's relations: the bytes lex to some tokens
(`Surface0.Lexes`) that derive exactly that program (`Surface1.Derives`). `frontEnd_eq_sparse`
lets the kernel evaluate it through the parser's sparse table. -/

namespace ConcreteChecks.StageInterfaces.Frontend.Slice1FrontEnd

open Concrete
open ConcreteSpec ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan
open ConcreteSpec.StageInterface ConcreteSpec.StageGrammar

/-- A text's bytes as the single file of a Slice 1 project. -/
def mkSource (bytes : ByteArray) : Source :=
  ⟨Project.singleton mainSourcePath (SourceText.ofBytes bytes.data.toList), ⟨0⟩, sliceOne⟩

private def decodeWith (run : ParserView →
    Nat × Option (Except ParseRefusal (Parsed (earlySharedGrammar.value earlySharedGrammar.start))))
    (text : String) : Option Surface1.SourceProgram :=
  match Lex.lexStream (mkSource text.toUTF8) with
  | .error _ => none
  | .ok stream =>
    match (run stream.parserView).2 with
    | some (.ok out) =>
      match IntegratedCore.elaborate sliceOne out with
      | .ok (.pending _ (.one src) _) => some src
      | _ => none
    | _ => none

/-- The source program the registered Slice 1 front end reads from a source text. -/
def frontEnd : String → Option Surface1.SourceProgram := decodeWith (sliceParser sliceOne).run

theorem frontEnd_eq_sparse : frontEnd = decodeWith Parse.KernelEval.runEarlySparse := by
  unfold frontEnd
  rw [funext (Parse.KernelEval.sliceParser_run_eq_sparse_for sliceOne)]

private theorem mkSource_fileAt (bytes : ByteArray) :
    (mkSource bytes).project.fileAt (mkSource bytes).entryFile =
      some (File.load mainSourcePath (SourceText.ofBytes bytes.data.toList)) := rfl

/-- Every program the front end reads from a text is derived, by the specification's relations,
from tokens its bytes lex to. -/
theorem frontEnd_sound {text : String} {src : Surface1.SourceProgram} (h : frontEnd text = some src) :
    ∃ tokens, Surface0.Lexes text.toUTF8 tokens ∧ Surface1.Derives tokens src := by
  unfold frontEnd decodeWith at h
  split at h
  · cases h
  · rename_i stream hlex
    split at h
    · rename_i out hrun
      split at h
      · rename_i heq
        cases h
        obtain ⟨hsrc, tree, prog, htree, hdec, hderives, _⟩ :=
          Parse.lexed_slice1_decodes (sliceParser sliceOne) (Lex.Bridge.lexStream_lexes hlex) rfl hrun
        have hout : out = ⟨mkSource text.toUTF8, .inl tree⟩ := by
          cases out with
          | mk source t => cases hsrc; cases htree; rfl
        have helab := IntegratedCore.elaborate_sliceOne_inl (mkSource text.toUTF8) tree rfl
        rw [hdec] at helab
        rw [hout] at heq
        have hsame := heq.symm.trans helab
        injection hsame with hpending
        injection hpending with _ _ hform
        injection hform with hprog
        subst hprog
        refine ⟨Parse.surfaceTokens stream, ?_, (hderives _).mpr rfl⟩
        have scanned := Parse.lexStream_surfaceTokens_eq (mkSource_fileAt text.toUTF8) hlex
        have hbytes : (⟨(File.load mainSourcePath
            (SourceText.ofBytes text.toUTF8.data.toList)).source.toBytes.toArray⟩ : ByteArray) =
            text.toUTF8 := by
          simp [File.load]
        rw [hbytes] at scanned
        exact Lex.lex_correct scanned
      · cases h
    · cases h

end ConcreteChecks.StageInterfaces.Frontend.Slice1FrontEnd
