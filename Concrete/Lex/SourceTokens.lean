import Concrete.Lex
import Concrete.Lex.StreamProofs
import ConcreteSpec.StageGrammar

/-!
# The registered lexer's stream and the lexical relation

`Concrete.Lex.lexStream source` lexes the entry file of a source. This module states what its answer
says of that file under the specification's lexical relation `Surface0.Lexes`:

* `LexesTo` is the relation on the entry file;
* `lexesTo_of_lexStream`: an accepted file derives the stream's tokens (`Parse.surfaceTokens`);
* `lexStream_of_lexesTo`: a file that derives tokens is accepted with them, or the scanner stops at its
  digit limit; `measured_of_lexStream` states what it measured there (`DigitLimitMeasured`).

Its imports do not reach the parser bridge (`Concrete/Parse.lean`) or the proofs that relate the source
semantics to Core (`Concrete/SourcePreparationProof.lean`), so a consumer of the lexical stage alone
(`ConcreteChecks/Exhaustive/Lexical.lean`) still builds when one of those proofs does not.
-/

namespace Concrete.Parse

open ConcreteSpec.Surface0
open ConcreteSpec.StageInterface
open ConcreteSpec.StageGrammar
open ConcreteSpec.Core.SourcePathSpan (File)

/-- Project a retained `TokenStream` to its `Surface0.Token` list, matching
`ConcreteSpec.StageGrammar.toSurface0Token`. -/
def surfaceTokens (stream : TokenStream) : List Token :=
  stream.parserView.tokens.toList.map toSurface0Token

private theorem runs_prepend_tokens (p : Lex.Bridge.RetainedPiece) (runs : Lex.Bridge.Runs) :
    (runs.prepend p).entries.map Prod.snd =
      match p with
      | .inl _ => runs.entries.map Prod.snd
      | .inr t => t :: runs.entries.map Prod.snd := by
  cases p with
  | inr t => rfl
  | inl raw =>
    cases runs with
    | mk entries trailing =>
      cases entries <;> rfl

private theorem group_tokens (pieces : List Lex.Bridge.RetainedPiece) :
    (Lex.Bridge.group pieces).entries.map Prod.snd =
      pieces.filterMap fun
        | .inl _ => none
        | .inr t => some t := by
  induction pieces with
  | nil => rfl
  | cons p rest ih =>
    change ((Lex.Bridge.group rest).prepend p).entries.map Prod.snd = _
    rw [runs_prepend_tokens, ih]
    cases p <;> rfl

private theorem retainPiece_surfaceToken (ref : Lex.LosslessStream)
    (piece : {p // p ∈ ref.pieces}) :
    (match Lex.Bridge.retainPiece ref piece with
      | .inl _ => none
      | .inr t => some (toSurface0Token t.decoded)) = piece.val.parserToken := by
  rcases piece with ⟨p, hp⟩
  cases p with
  | whitespace s => rfl
  | lineComment s => rfl
  | token val s =>
    cases val with
    | parsed v =>
      cases v with
      | fixed kind plain =>
        cases s
        rfl
      | name name => rfl
      | integer n radix suffix => rfl
    | stringLiteral text => rfl
    | byteLiteral byte => rfl
    | label name => rfl

private theorem filterMap_attach_eq {α β : Type} (xs : List α)
    (f : {x // x ∈ xs} → Option β) (g : α → Option β)
    (h : ∀ p : {x // x ∈ xs}, f p = g p.val) :
    xs.attach.filterMap f = xs.filterMap g := by
  induction xs with
  | nil => rfl
  | cons x rest ih =>
    simp only [List.attach_cons, List.filterMap_cons, List.filterMap_map, Function.comp_def]
    rw [h ⟨x, List.mem_cons_self⟩]
    have hrest := ih (fun p => f ⟨p.val, List.mem_cons_of_mem _ p.property⟩)
      (fun p => h ⟨p.val, List.mem_cons_of_mem _ p.property⟩)
    cases g x <;> simp [hrest]

private theorem retain_surfaceTokens (source : Source) (ref : Lex.LosslessStream) :
    surfaceTokens (Lex.Bridge.retain source ref) = ref.parserView := by
  unfold surfaceTokens TokenStream.parserView Lex.Bridge.retain Lex.Bridge.Runs.stream
    Lex.LosslessStream.parserView
  simp only [List.map_map, Function.comp_def]
  have hgrp :
      ((Lex.Bridge.group (ref.pieces.attach.map (Lex.Bridge.retainPiece ref))).entries.map Prod.snd) =
        (ref.pieces.attach.map (Lex.Bridge.retainPiece ref)).filterMap (fun
          | .inl _ => none
          | .inr t => some t) :=
    group_tokens _
  calc
    List.map (fun x => toSurface0Token x.2.decoded)
        (Lex.Bridge.group (ref.pieces.attach.map (Lex.Bridge.retainPiece ref))).entries
      = ((Lex.Bridge.group (ref.pieces.attach.map (Lex.Bridge.retainPiece ref))).entries.map Prod.snd).map
          (fun t => toSurface0Token t.decoded) := by
            rw [List.map_map]; rfl
    _ = ((ref.pieces.attach.map (Lex.Bridge.retainPiece ref)).filterMap (fun
          | .inl _ => none
          | .inr t => some t)).map (fun t => toSurface0Token t.decoded) := by
            rw [hgrp]
    _ = ref.pieces.attach.filterMap (fun piece =>
          match Lex.Bridge.retainPiece ref piece with
          | .inl _ => none
          | .inr t => some (toSurface0Token t.decoded)) := by
            rw [List.map_filterMap, List.filterMap_map]
            congr 1
            funext piece
            dsimp only [Function.comp_def]
            cases Lex.Bridge.retainPiece ref piece <;> rfl
    _ = ref.pieces.filterMap Lex.Piece.parserToken :=
          filterMap_attach_eq ref.pieces _ Lex.Piece.parserToken (retainPiece_surfaceToken ref)

/-- For any loaded project file, `Lex.lexStream` produces the exact same
`Surface0.Token` stream as `Lex.lex`. -/
theorem lexStream_surfaceTokens_eq {source : Source} {file : File} {stream : TokenStream}
    (hfile : source.project.fileAt source.entryFile = some file)
    (hlex : Concrete.Lex.lexStream source = .ok stream) :
    Concrete.Lex.lex ⟨file.source.toBytes.toArray⟩ source.entryFile = .ok (surfaceTokens stream) := by
  unfold Concrete.Lex.lexStream at hlex
  rw [hfile] at hlex
  dsimp only at hlex
  split at hlex
  · rename_i ref hloss
    cases Except.ok.inj hlex
    rw [retain_surfaceTokens]
    unfold Concrete.Lex.lex
    rw [hloss]
    rfl
  · rename_i e herr
    have hf := Concrete.Lex.lexLossless_failure herr
    cases e with
    | source c =>
      cases c with
      | lexical _ _ => cases hlex
      | parser _ _ | surface _ | core _ _ _ _ => exact False.elim hf
    | path _ | missingLocation _ | backendResource _ _ _ _ | ssaWork _ _ _ | stackBudget _ _ _ _ | sourceLimit _ _ _ | backendProfile _ _
    | toolFailure _ | manifest _ | usageError _ | internal _ => exact False.elim hf

end Concrete.Parse

namespace Concrete.Lex

open Concrete.Interfaces
open ConcreteSpec.Core ConcreteSpec.StageInterface ConcreteSpec.StageGrammar

/-- The specification's lexical stage: the entry file of `input` derives the token list `toks`
under the lexical relation `Surface0.Lexes`, with spans in the entry file. `Slice0Rules.Lexed@2`
names the same relation with spans in file 0; `Concrete.Lex.lexes_relabel` moves a derivation
between files, and `Concrete.Lex.lexes_unique` makes the token list unique. -/
def LexesTo (input : Source) (toks : List ConcreteSpec.Surface0.Token) : Prop :=
  ∃ file, input.project.fileAt input.entryFile = some file ∧
    ConcreteSpec.Surface0.Lexes ⟨file.source.toBytes.toArray⟩ toks input.entryFile

/-- The digit-limit measurement of the entry file at `span`: `limit` is the scanner's configured
limit, and reading the file as trivia and complete tokens reaches an integer literal whose digit
run `Slice0Rules.WithinLimit` refuses against it; the literal through the first digit past the
limit is an integer literal, and `span` is that digit's span in the entry file
(`Concrete.Lex.DigitRunExceeds`, stated with the lexical relation's judgments, not the scanner's
tag). -/
def DigitLimitMeasured (input : Source) (limit : Nat) (span : ConcreteSpec.Surface0.Span) : Prop :=
  limit = Concrete.Lex.integerDigitLimit ∧ ∃ file, input.project.fileAt input.entryFile = some file ∧
    Concrete.Lex.DigitRunExceeds ⟨file.source.toBytes.toArray⟩ input.entryFile limit span

/-- The registered lexer's stream projects to the scanner's parser view of the entry file
(`Parse.lexStream_surfaceTokens_eq`). -/
private theorem scanned_of_lexStream {input : Source} {stream : TokenStream}
    (lexed : Concrete.Lex.lexStream input = .ok stream) :
    ∃ file, input.project.fileAt input.entryFile = some file ∧ ∃ scanned,
      Concrete.Lex.lexLossless ⟨file.source.toBytes.toArray⟩ input.entryFile = .ok scanned ∧
      Parse.surfaceTokens stream = scanned.parserView := by
  cases found : input.project.fileAt input.entryFile with
  | none =>
    have refuses : LexRefuses input (.missingFile input.entryFile) := by simp [LexRefuses, found]
    rw [(Concrete.Lex.Bridge.lexStream_refuses input _).mpr refuses] at lexed
    cases lexed
  | some file =>
    have scanned := Parse.lexStream_surfaceTokens_eq found lexed
    unfold Concrete.Lex.lex at scanned
    cases scan : Concrete.Lex.lexLossless ⟨file.source.toBytes.toArray⟩ input.entryFile with
    | error _ => rw [scan] at scanned; cases scanned
    | ok stream' =>
      rw [scan] at scanned
      exact ⟨file, rfl, stream', scan, (Except.ok.inj scanned).symm⟩

/-- The registered lexer's stream carries the lexical stage's token list. -/
theorem lexesTo_of_lexStream {input : Source} {stream : TokenStream}
    (lexed : Concrete.Lex.lexStream input = .ok stream) : LexesTo input (Parse.surfaceTokens stream) := by
  obtain ⟨file, found, scanned, scan, tokens⟩ := scanned_of_lexStream lexed
  exact ⟨file, found, tokens ▸ Concrete.Lex.lexLossless_correct scan⟩

/-- The registered lexer produces the lexical stage's token list, unless it stops at the digit
limit (scanner completeness, `Concrete.Lex.lexLossless_complete`). -/
theorem lexStream_of_lexesTo {input : Source} {toks : List ConcreteSpec.Surface0.Token}
    (lexes : LexesTo input toks) :
    (∃ stream, Concrete.Lex.lexStream input = .ok stream ∧ Parse.surfaceTokens stream = toks) ∨
      ∃ limit span, Concrete.Lex.lexStream input = .error (.source (.lexical (.digitLimit limit) span)) := by
  obtain ⟨file, found, derivation⟩ := lexes
  rcases Concrete.Lex.lexLossless_complete derivation with ⟨scanned, scan, view⟩ | ⟨limit, span, limited⟩
  · left
    cases lexed : Concrete.Lex.lexStream input with
    | ok stream =>
      obtain ⟨file', found', scanned', scan', tokens⟩ := scanned_of_lexStream lexed
      rw [found] at found'
      cases found'
      rw [scan] at scan'
      cases scan'
      exact ⟨stream, rfl, tokens.trans view⟩
    | error r =>
      have refuses := (Concrete.Lex.Bridge.lexStream_refuses input r).mp lexed
      unfold LexRefuses at refuses
      rw [found] at refuses
      cases r with
      | missingFile => exact (refuses : False).elim
      | source cause =>
        change Concrete.Lex.lexLossless _ _ = _ at refuses
        rw [scan] at refuses
        cases refuses
  · right
    refine ⟨limit, span, (Concrete.Lex.Bridge.lexStream_refuses input _).mpr ?_⟩
    unfold LexRefuses
    rw [found]
    exact limited

/-- The lexical stage's token list is unique. -/
theorem lexesTo_unique {input : Source} {toks toks' : List ConcreteSpec.Surface0.Token}
    (lexes : LexesTo input toks) (lexes' : LexesTo input toks') : toks = toks' := by
  obtain ⟨file, found, derivation⟩ := lexes
  obtain ⟨file', found', derivation'⟩ := lexes'
  rw [found] at found'
  cases found'
  exact Concrete.Lex.lexes_unique derivation derivation'

/-- A digit-limit refusal of the registered lexer carries the measurement
(`Concrete.Lex.lexLossless_digitLimit`). -/
theorem measured_of_lexStream {input : Source} {limit : Nat} {span : ConcreteSpec.Surface0.Span}
    (refused : Concrete.Lex.lexStream input = .error (.source (.lexical (.digitLimit limit) span))) :
    DigitLimitMeasured input limit span := by
  have refuses := (Concrete.Lex.Bridge.lexStream_refuses input _).mp refused
  unfold LexRefuses at refuses
  cases found : input.project.fileAt input.entryFile with
  | none =>
    rw [found] at refuses
    cases refuses
  | some file =>
    rw [found] at refuses
    obtain ⟨same, measured⟩ := Concrete.Lex.lexLossless_digitLimit refuses
    exact ⟨same, file, found, measured⟩

end Concrete.Lex
