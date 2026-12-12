import Concrete.Lex
import ConcreteSpec.Proofs.Ident
import Concrete.CheckAnswer

open Concrete ConcreteSpec.Surface0
open ConcreteSpec.Core (FileId SourcePath SourceText)
open ConcreteSpec.Core.SourcePathSpan

-- Production must keep a space and a second slash pair inside the comment.
example : (Lex.lexLossless "//a //b".toUTF8).map Lex.LosslessStream.pieces =
    .ok [.lineComment ⟨0, 7, 1, 1, ⟨0⟩⟩] := rfl

-- Even if the ranges cover every byte, the first comment in the split is invalid.
example : ¬ Lex.PieceMeaning ⟨0⟩ {} false [47, 47, 97] [32, 47, 47, 98]
    (.lineComment ⟨0, 3, 1, 1, ⟨0⟩⟩) := by
  intro meaning
  cases meaning with
  | comment _ closed =>
    have comment := closed rfl
    cases comment with
    | intro body =>
      have maximal : CommentBody [97, 32, 47, 47, 98] [] := by
        repeat first | exact .eof | apply CommentBody.cons <;> try decide
      exact (by decide : [32, 47, 47, 98] ≠ []) (commentBody_unique body maximal)

-- Slash is a punctuation token, but a comment opener takes precedence.
example : ¬ Lex.PieceMeaning ⟨0⟩ {} false [47] [47, 97]
    (.token (.parsed (.fixed .slash)) ⟨0, 1, 1, 1, ⟨0⟩⟩) := by
  intro meaning
  cases meaning with
  | token stopped _ _ =>
    have skipped : Trivia [47, 47, 97] [] := Lex.skipTrivia_sound rfl
    cases Lex.trivia_unique stopped skipped

example : ¬ (Lex.LosslessValue.parsed (.fixed .stringLiteral)).Payload [34, 34] [34, 34] [] := by
  intro payload
  exact payload.1 rfl

private def path (name : String) : Concrete.CheckAnswer.Check SourcePath :=
  match SourcePath.parse (.ofBytes name.toUTF8.data.toList) with
  | .ok value => pure value
  | .error _ => Concrete.CheckAnswer.fail (s!"invalid lexer fixture path {name}")

private def project (paths : List SourcePath) (source : SourceText) : Concrete.CheckAnswer.Check Project :=
  match checked : SourcePath.Project.check paths with
  | .error _ => Concrete.CheckAnswer.fail ("invalid lexer fixture project")
  | .ok () => pure <| Project.load (paths.map (File.load · source)).toArray (by
      simpa [List.map_map, Function.comp_def, File.load] using
        SourcePath.Project.check_safety paths checked)

private def firstPiece (origin : Project) (id : FileId) : Concrete.CheckAnswer.Check (Lex.Piece × ScopedSpan origin) := do
  let .ok stream := Lex.lexProject origin id | Concrete.CheckAnswer.fail ("project lexer refused a fixture")
  match h : stream.pieces with
  | [] => Concrete.CheckAnswer.fail ("project lexer dropped the first piece")
  | piece :: _ =>
    let some issued := stream.scopePiece piece (by rw [h]; simp)
      | Concrete.CheckAnswer.fail ("failed to scope the first piece")
    pure (piece, issued)

private def bridgeControl (filePath : SourcePath) : Concrete.CheckAnswer.Check Unit := do
  let names := wordTokens.map Prod.fst
  let identifiers := names.map (· ++ "x") ++ intrinsicNames ++
    ["Option", "Result", "Heap", "Vec", "String", "math", "self", "as", "vec_pop", "alloc_array", "free_array", "string_length"]
  let spellings := names ++ identifiers
  let source := " //é\r\n" ++ String.intercalate " " spellings ++
    " 42u8 0x2au16 \"a\\n\" '\\t' 'loop //tail\r\n"
  let bytes := source.toUTF8
  let files ← project [filePath, ← path "tokens.con"] (.ofBytes bytes.data.toList)
  let input : ConcreteSpec.StageInterface.Source := ⟨files, ⟨1⟩, ConcreteSpec.StageInterface.slice0⟩
  let .ok stream := Lex.lexStream input | Concrete.CheckAnswer.fail ("refused bridge fixture")
  unless stream.parserView.invalidSpan.isNone && stream.source.entryFile == input.entryFile &&
      (ConcreteSpec.StageInterface.reconstruct input.entryFile stream.tokens stream.trivia).any
        (·.data == bytes.data) do Concrete.CheckAnswer.fail ("entry, coordinates or lossless replay changed")
  unless stream.tokens.size == spellings.length + 5 &&
      (stream.trivia[0]?.getD #[]).toList.map (·.value.data) == [" ".toUTF8.data, "//é".toUTF8.data, "\r\n".toUTF8.data] &&
      (stream.trivia.back?.getD #[]).toList.map (·.value.data) == [" ".toUTF8.data, "//tail".toUTF8.data, "\r\n".toUTF8.data] do
    Concrete.CheckAnswer.fail ("changed token count or trivia boundaries")
  for ((spelling, terminal), i) in wordTokens.zipIdx do
    let some token := stream.tokens[i]? | Concrete.CheckAnswer.fail (spelling)
    unless token.decoded.value.kind == terminal && token.spelling.data == spelling.toUTF8.data do
      Concrete.CheckAnswer.fail (s!"lost reservation or spelling for {spelling}")
  for (spelling, i) in identifiers.zipIdx do
    let some token := stream.tokens[names.length + i]? | Concrete.CheckAnswer.fail (spelling)
    unless token.decoded.value == .name spelling do Concrete.CheckAnswer.fail (s!"split or reserved {spelling}")
  let payloads := (stream.tokens.toList.drop spellings.length).map (·.decoded.value)
  unless payloads == [.integer 42 .decimal (some .u8), .integer 42 .hexadecimal (some .u16),
      .stringLiteral [97,10], .byteLiteral 9, .label ⟨"loop"⟩] do
    Concrete.CheckAnswer.fail ("changed decoded integer, string, byte or label")
  let .error (.missingFile ⟨2⟩) := Lex.lexStream {input with entryFile := ⟨2⟩}
    | Concrete.CheckAnswer.fail ("missing entry did not retain its file ID")
  for spelling in ["", " //é\r\n"] do
    let emptyFile ← project [filePath] (.ofBytes spelling.toUTF8.data.toList)
    let .ok empty := Lex.lexStream {input with project := emptyFile, entryFile := ⟨0⟩}
      | Concrete.CheckAnswer.fail ("refused empty or trivia-only source")
    unless empty.tokens.isEmpty && empty.trivia.size == 1 &&
        (ConcreteSpec.StageInterface.reconstruct ⟨0⟩ empty.tokens empty.trivia).any
          (·.data == spelling.toUTF8.data) do Concrete.CheckAnswer.fail ("lost EOF trivia")
  let malformed ← project [filePath] (.ofBytes "return ; @".toUTF8.data.toList)
  let .error (.source cause@(.lexical .character ⟨9, 10, 1, 10, ⟨0⟩⟩)) :=
    Lex.lexStream {input with project := malformed, entryFile := ⟨0⟩}
    | Concrete.CheckAnswer.fail ("scanner failure lost its location or precedence")
  unless (Refusal.source cause).message == "unexpected character at byte 9" do
    Concrete.CheckAnswer.fail (s!"wrong malformed diagnostic: {(Refusal.source cause).message}")
  let returnPrefix := "fn main() -> u8 { return "
  let nulContexts := ["f", "fn ma", "return ident", "return -", "return \"é"] ++
    ["'a", "/", "0x1", "1u8"].map (returnPrefix ++ ·)
  -- Each case's span covers the offending scalar: one byte for NUL, three for a BOM.
  let invalidSources := nulContexts.map (fun before => (before, [0], ConcreteSpec.StageInterface.DecodeReason.nul, 1)) ++
    [("fn ma", [0xef, 0xbb, 0xbf] ++ "in() -> u8 { return 0; }".toUTF8.data.toList, .bom, 3)]
  for (before, bytes, reason, width) in invalidSources do
    let prefixBytes := before.toUTF8.data.toList
    let invalid ← project [filePath] (.ofBytes (prefixBytes ++ bytes))
    let .error (.source cause@(.lexical (.encoding found) span)) :=
      Lex.lexStream {input with project := invalid, entryFile := ⟨0⟩}
      | Concrete.CheckAnswer.fail (s!"accepted {repr reason} after {before}")
    let diagnostic := (Refusal.source cause).message
    unless found == reason && span.start == prefixBytes.length &&
        span.stop == prefixBytes.length + width && span.fileId == ⟨0⟩ &&
        diagnostic == s!"invalid source at byte {prefixBytes.length}: {repr reason}" do
      Concrete.CheckAnswer.fail (s!"wrong {repr reason} diagnostic after {before}: {diagnostic}")
  let expectedLimit := Lex.integerDigitLimit
  let expectedSpan : Span := ⟨1 + expectedLimit, 2 + expectedLimit, 1, 2 + expectedLimit, ⟨0⟩⟩
  let large ← project [filePath] (.ofBytes (" " ++ String.ofList (List.replicate (expectedLimit + 1) '9')).toUTF8.data.toList)
  let .error (.source cause@(.lexical (.digitLimit limit) span)) :=
    Lex.lexStream {input with project := large, entryFile := ⟨0⟩}
    | Concrete.CheckAnswer.fail ("digit limit became a syntax error")
  unless limit == expectedLimit && span == expectedSpan &&
      (Refusal.source cause).code == "RESOURCE" && (Refusal.source cause).exitCode == 2 do
    Concrete.CheckAnswer.fail ("wrong digit limit")

def main : IO UInt32 := Concrete.CheckAnswer.check do
  let first ← path "a.con"
  bridgeControl first
  let second ← path "b.con"
  let source := SourceText.ofBytes "//a //b\r\nword".toUTF8.data.toList
  let origin ← project [first, second] source
  let otherName ← project [second] source
  let reordered ← project [second, first] source
  let edited ← project [first] (.ofBytes "//z //b\r\nword".toUTF8.data.toList)
  let (a, aSpan) ← firstPiece origin ⟨0⟩
  let (b, _) ← firstPiece origin ⟨1⟩
  unless a.span.fileId == ⟨0⟩ && b.span.fileId == ⟨1⟩ && a != b do
    Concrete.CheckAnswer.fail ("identical bytes permitted substituting a piece from another file")
  unless (bindSource origin origin aSpan).isSome &&
      (bindSource origin reordered aSpan).isSome &&
      (bindSource origin otherName aSpan).isNone &&
      (bindSource origin edited aSpan).isNone do
    Concrete.CheckAnswer.fail ("lexer piece did not bind to its exact path and bytes")
