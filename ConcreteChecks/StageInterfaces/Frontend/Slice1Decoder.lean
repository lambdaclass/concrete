import ConcreteSpec.StageInterface
import ConcreteSpec.Spec.SliceGrammar
import ConcreteSpec.Surface1
import Concrete.Lex
import Concrete.Parse

/-! Controls for the located Slice 1 decoder (brief-v2 step 4).

Every program here comes from bytes through the registered route: the certified lexer
`Lex.lexStream`, the registered `sliceParser sliceOne` and `decodeSurface1`. Expected locations
are written independently as byte offsets, 1-based lines and 1-based byte columns of the source
text. -/

namespace ConcreteChecks.StageInterfaces.Frontend.Slice1Decoder

open Concrete
open ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan
open ConcreteSpec.StageInterface ConcreteSpec.StageGrammar
open ConcreteSpec.Surface1 (SourceProgram Statement)

private def mkSource (bytes : ByteArray) : Source :=
  ⟨Project.singleton mainSourcePath (SourceText.ofBytes bytes.data.toList), ⟨0⟩, sliceOne⟩

private def decodeWith (run : ParserView →
    Nat × Option (Except ParseRefusal (Parsed (earlySharedGrammar.value earlySharedGrammar.start))))
    (bytes : ByteArray) : Option SourceProgram :=
  match Lex.lexStream (mkSource bytes) with
  | .error _ => none
  | .ok stream =>
    match (run stream.parserView).2 with
    | some (.ok out) =>
      match out.tree with
      | .inl tree => decodeSurface1 tree
      | .inr empty => nomatch empty
    | _ => none

/-- The registered Slice 1 front end through decoding. -/
def decodeFront (bytes : ByteArray) : Option SourceProgram :=
  decodeWith (sliceParser sliceOne).run bytes

private theorem decodeFront_eq_sparse (bytes : ByteArray) :
    decodeFront bytes = decodeWith Parse.KernelEval.runEarlySparse bytes := by
  have hrun : (sliceParser sliceOne).run = Parse.KernelEval.runEarlySparse :=
    funext (Parse.KernelEval.sliceParser_run_eq_sparse_for sliceOne)
  unfold decodeFront
  rw [hrun]

/-- A location on line `line`, whose first byte of the line is at `lineStart`. -/
private def at_ (line lineStart start stop : Nat) : ConcreteSpec.Surface0.Span :=
  ⟨start, stop, line, start - lineStart + 1, ⟨0⟩⟩

/-- Grouped and repeated tokens. Each read of the repeated `a` keeps its own location, the
grouped left operand's parentheses fall inside the return operand's extent, and the two `+`
sites take slots 1 and 2 after the one-slot binding.
`fn main() -> u8 { let a: u8 = 1; return (a + a) + a; }` -/
theorem grouped_repeated_locations :
    (decodeFront "fn main() -> u8 { let a: u8 = 1; return (a + a) + a; }".toUTF8).map
        (fun p => (p.body.map Statement.spans, p.writtenSites)) =
      some ([[at_ 1 0 22 23, at_ 1 0 25 27, at_ 1 0 30 31, at_ 1 0 30 31, at_ 1 0 18 32],
          [at_ 1 0 41 42, at_ 1 0 45 46, at_ 1 0 43 44, at_ 1 0 50 51, at_ 1 0 48 49,
            at_ 1 0 40 51, at_ 1 0 33 52]],
        [(1, at_ 1 0 43 44), (2, at_ 1 0 48 49)]) := by
  rw [decodeFront_eq_sparse]
  decide +kernel

/-- Negative control for the same bytes: exchanging the locations of the first two reads of
`a`, the only change, is not the decoded program. -/
theorem grouped_repeated_swapped_refused :
    (decodeFront "fn main() -> u8 { let a: u8 = 1; return (a + a) + a; }".toUTF8).map
        (fun p => (p.body.map Statement.spans, p.writtenSites)) ≠
      some ([[at_ 1 0 22 23, at_ 1 0 25 27, at_ 1 0 30 31, at_ 1 0 30 31, at_ 1 0 18 32],
          [at_ 1 0 45 46, at_ 1 0 41 42, at_ 1 0 43 44, at_ 1 0 50 51, at_ 1 0 48 49,
            at_ 1 0 40 51, at_ 1 0 33 52]],
        [(1, at_ 1 0 43 44), (2, at_ 1 0 48 49)]) := by
  rw [decodeFront_eq_sparse]
  decide +kernel

/-- Multibyte text. Offsets and columns count UTF-8 bytes: the two-byte `é` and `ü` in the
comment put line 2 at byte 27, two bytes later than a character count would.
`fn main() -> u8 { // é ü` then `  return 0; }` -/
theorem multibyte_locations :
    (decodeFront "fn main() -> u8 { // é ü\n  return 0; }".toUTF8).map
        (fun p => (p.nameSpan, p.body.map Statement.spans, p.closeBrace)) =
      some (at_ 1 0 3 7, [[at_ 2 27 36 37, at_ 2 27 36 37, at_ 2 27 29 38]], at_ 2 27 39 40) := by
  rw [decodeFront_eq_sparse]
  decide +kernel

/-- CRLF line endings. CR ends the line and the following LF completes the same ending, so
each statement starts at column 3 of the next line and the closing brace at column 1.
`fn main() -> u8 {\r\n  let x: u8 = 1;\r\n  return x;\r\n}` -/
theorem crlf_locations :
    (decodeFront "fn main() -> u8 {\r\n  let x: u8 = 1;\r\n  return x;\r\n}".toUTF8).map
        (fun p => (p.body.map Statement.span, p.closeBrace)) =
      some ([at_ 2 19 21 35, at_ 3 37 39 48], at_ 4 50 50 51) := by
  rw [decodeFront_eq_sparse]
  decide +kernel

/-- Written site slots for a compound right operand: the atomic left `256` reserves slot 0,
the inner addition takes slot 1 and the outer addition slot 2.
`fn main() -> u8 { return 256 + (257 + 1); }` -/
theorem atomic_left_reserves_slot :
    (decodeFront "fn main() -> u8 { return 256 + (257 + 1); }".toUTF8).map
        SourceProgram.writtenSites =
      some [(1, at_ 1 0 36 37), (2, at_ 1 0 29 30)] := by
  rw [decodeFront_eq_sparse]
  decide +kernel

/-- Written site slots for two compound operands: no reservation, sites in emission order.
`fn main() -> u8 { return (1 + 2) + (200 + 56); }` -/
theorem compound_operands_slots :
    (decodeFront "fn main() -> u8 { return (1 + 2) + (200 + 56); }".toUTF8).map
        SourceProgram.writtenSites =
      some [(0, at_ 1 0 28 29), (1, at_ 1 0 40 41), (2, at_ 1 0 33 34)] := by
  rw [decodeFront_eq_sparse]
  decide +kernel

/-- Declaration, constructor, destructure and call locations, and the abort slot after two
one-slot bindings.
`struct S {}` then `fn main() -> u8 { let s: S = S {}; let S {} = move s; abort(); }` -/
theorem struct_and_abort_locations :
    (decodeFront
        "struct S {}\nfn main() -> u8 { let s: S = S {}; let S {} = move s; abort(); }".toUTF8).map
        (fun p => (p.decls.map ConcreteSpec.Surface1.Decl.spans, p.body.map Statement.spans,
          p.writtenSites)) =
      some ([[at_ 1 0 7 8, at_ 1 0 0 11]],
        [[at_ 2 12 34 35, at_ 2 12 37 38, at_ 2 12 41 42, at_ 2 12 41 45, at_ 2 12 41 45,
            at_ 2 12 30 46],
          [at_ 2 12 51 52, at_ 2 12 54 55, at_ 2 12 58 62, at_ 2 12 63 64, at_ 2 12 58 64,
            at_ 2 12 47 65],
          [at_ 2 12 66 71, at_ 2 12 66 74]],
        [(2, at_ 2 12 66 71)]) := by
  rw [decodeFront_eq_sparse]
  decide +kernel

end ConcreteChecks.StageInterfaces.Frontend.Slice1Decoder
