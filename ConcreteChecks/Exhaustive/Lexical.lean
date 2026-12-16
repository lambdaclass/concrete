import Concrete.Driver.Refusals

/-!
# The lexical stage of the specification, executed on the bytes of a file

The specification's lexical rules are the relation `Surface0.Lexes` (`Slice0Rules.Lexed@2`) and the
first encoding failure `Surface0.SourceFailure`; neither is executable. `lexical` executes them with
the compiler's scanner, `Concrete.Lex.lexStream`, and its result is used only through the theorem
`lexical_correct`:

* `tokens`: the stream's lexical projection is the file's token list under `Surface0.Lexes`
  (`Driver.Refusals.lexesTo_of_lexStream`; `Lex.lexes_unique` makes that list the only one);
* `refused`: no token list is related to the file (`Lex.lexLossless_complete`), the span is its
  `Lex.LexicalStop` (`Lex.lexLossless_stop`; `Lex.LexicalStop.unique` makes it the only one), and the
  stage is `encoding` exactly when the bytes have a `SourceFailure`.

The scanner also stops at a digit run longer than `Lex.integerDigitLimit`. That is a resource limit
(`Slice0Rules.WithinLimit@1`) and no refusal by the lexical rules, so `lexical` does not report it as
one: it reads the file again with `scan`, which has no limit and is proved sound here (`scan_sound`).
`scannerCutoff` reports the limit separately.

Limits.

* `LexicalStop` is stated in `Concrete/Lex.lean`, not in `ConcreteSpec`. The decisions fix the location
  of an unrecognized character. Where a longer unit is refused they do not say whether the location is
  inside the unit or at its first byte (finding F3 of `ConcreteChecks/IndependentSpec/Compare.lean`);
  `LexicalStop` is the first reading.
* `scan` reads words, integers and punctuation. A file past the digit limit that also holds a string,
  a byte literal or a label, or that has a lexical error after the long run, is `undetermined`, which
  every caller reports as a failure of the check.
-/

namespace Exhaustive

open ConcreteSpec.Surface0 ConcreteSpec.StageInterface ConcreteSpec.StageGrammar
open Concrete.Lex Concrete.Driver.Refusals

/-! ## Reading without the digit limit -/

/-- The word, integer or punctuation token at the front of `input`, its lexeme and the rest. -/
def scanToken (input : List Nat) : Option (ConcreteSpec.Surface0.TokenValue × List Nat × List Nat) :=
  match identifier input with
  | some (name, rest) => some (wordValue (scalarText name), name, rest)
  | none =>
    match integerLiteral input with
    | .error _ => none
    | .ok (some i) => some (.integer i.value (splitRadix input).1 i.suffix, i.lexeme, i.rest)
    | .ok none => do
      let (lexeme, rest) ← longestMatch punctuationScalars input
      let entry ← punctuation.attach.find? fun e => e.val.1 == scalarText lexeme
      return (.fixed entry.val.2 (punctuation_fixed entry.property), lexeme, rest)

theorem scanToken_sound {input lexeme rest : List Nat} {value : ConcreteSpec.Surface0.TokenValue}
    (scanned : scanToken input = some (value, lexeme, rest)) : Tokenizes input lexeme rest value := by
  unfold scanToken at scanned
  split at scanned
  · rename_i name tail word
    cases scanned
    exact .word (identifier_sound word)
  · split at scanned
    · cases scanned
    · rename_i i integer
      cases scanned
      have literal := integerLiteral_sound integer
      cases literal with
      | intro same run accepted body suffix =>
        subst same
        rw [splitRadix_of_integer run body suffix]
        exact .integer run accepted body suffix
    · obtain ⟨found, matched, scanned⟩ := Option.bind_eq_some_iff.mp scanned
      obtain ⟨entry, looked, scanned⟩ := Option.bind_eq_some_iff.mp scanned
      cases scanned
      have longest := longestMatch_sound punctuationScalars input
      rw [matched] at longest
      have same : entry.val.1 = scalarText found.1 := by simpa using List.find?_some looked
      exact .punct longest (same ▸ entry.property)

/-- The tokens of `input`, which starts at `pos`. -/
def scan (fileId : ConcreteSpec.Core.FileId) : Nat → Position → List Nat → Option (List Token)
  | 0, _, _ => none
  | fuel + 1, pos, input =>
    match skipTrivia input with
    | .error _ => none
    | .ok remaining =>
      let trivia := input.take (input.length - remaining.length)
      if input = trivia ++ remaining then
        if remaining = [] then some []
        else
          match scanToken remaining with
          | none => none
          | some (value, lexeme, rest) =>
            let start := trivia.foldl Position.advance pos
            let stop := lexeme.foldl Position.advance start
            (scan fileId fuel stop rest).map (⟨value, start.span stop fileId⟩ :: ·)
      else none

theorem scan_sound {fileId : ConcreteSpec.Core.FileId} {fuel : Nat} {pos : Position}
    {input : List Nat} {toks : List Token} (scanned : scan fileId fuel pos input = some toks) :
    TokenStream fileId pos input toks := by
  induction fuel generalizing pos input toks with
  | zero => cases scanned
  | succ fuel ih =>
    unfold scan at scanned
    split at scanned
    · cases scanned
    · rename_i remaining skipped
      have trivia := skipTrivia_sound skipped
      dsimp only at scanned
      generalize input.take (input.length - remaining.length) = before at scanned
      split at scanned
      · rename_i split
        split at scanned
        · rename_i done
          cases scanned
          exact .eof (done ▸ trivia)
        · split at scanned
          · cases scanned
          · rename_i value lexeme rest token
            obtain ⟨tail, read, rfl⟩ := Option.map_eq_some_iff.mp scanned
            have step := TokenStream.cons (fileId := fileId) (pos := pos) (trivia := before)
              (split ▸ trivia) (scanToken_sound token) (ih read)
            rw [split]
            exact step
      · cases scanned

/-- The parser's form of a token that carries no literal payload. -/
def located (token : Token) : Option (Located ConcreteSpec.StageInterface.TokenValue) :=
  let at_ (value : ConcreteSpec.StageInterface.TokenValue) : Located _ := ⟨surfaceFileSpan token.span, value⟩
  match token.value with
  | .name text => some (at_ (.name text))
  | .integer value radix suffix => some (at_ (.integer value radix suffix))
  | .fixed kind _ =>
    if plain : Terminal.HasPayload kind = false then some (at_ (.fixed kind plain)) else none

theorem located_projects {token : Token} {lifted : Located ConcreteSpec.StageInterface.TokenValue}
    (lift : located token = some lifted) : toSurface0Token lifted = token := by
  obtain ⟨value, span⟩ := token
  unfold located at lift
  cases value with
  | name | integer => cases lift; rfl
  | fixed kind _ =>
    dsimp only at lift
    split at lift
    · cases lift; rfl
    · cases lift

theorem mapM_located {toks : List Token}
    {lifted : List (Located ConcreteSpec.StageInterface.TokenValue)}
    (lift : toks.mapM located = some lifted) : lifted.map toSurface0Token = toks := by
  induction toks generalizing lifted with
  | nil => cases lift; rfl
  | cons token rest ih =>
    rw [List.mapM_cons] at lift
    obtain ⟨head, first, lift⟩ := Option.bind_eq_some_iff.mp lift
    obtain ⟨tail, more, lift⟩ := Option.bind_eq_some_iff.mp lift
    cases lift
    rw [List.map_cons, located_projects first, ih more]

/-! ## The lexical stage -/

/-- The entry file's bytes, as the scanner reads them. -/
def entryBytes (source : Source) : Option ByteArray :=
  (source.project.fileAt source.entryFile).map fun file => ⟨file.source.toBytes.toArray⟩

inductive Lexical where
  | tokens (tokens : List (Located ConcreteSpec.StageInterface.TokenValue))
  | refused (encoding : Bool) (span : Span)
  | undetermined

/-- The lexical stage's answer for the entry file of `source`. -/
def lexical (source : Source) : Lexical :=
  match lexStream source with
  | .ok stream => .tokens stream.parserView.tokens.toList
  | .error (.source (.lexical (.digitLimit _) _)) =>
    match entryBytes source with
    | none => .undetermined
    | some bytes =>
      match checkSource bytes.data.toList with
      | .error _ => .undetermined
      | .ok scalars =>
        match (scan source.entryFile (scalars.length + 1) {} scalars).bind (·.mapM located) with
        | some tokens => .tokens tokens
        | none => .undetermined
  | .error (.source (.lexical _ span)) =>
    match (entryBytes source).map (checkSource ·.data.toList) with
    | some (.error _) => .refused true span
    | _ => .refused false span
  | .error _ => .undetermined

/-- What `lexical` answers is what the specification's lexical rules say of the file. -/
def Lexical.Correct (source : Source) : Lexical → Prop
  | .tokens toks => LexesTo source (toks.map toSurface0Token)
  | .refused encoding span =>
    (¬ ∃ toks, LexesTo source toks) ∧
      ∃ bytes, entryBytes source = some bytes ∧ LexicalStop bytes source.entryFile span ∧
        (encoding = true ↔ ∃ offset, SourceFailure bytes.data.toList offset)
  | .undetermined => True

theorem lexical_correct (source : Source) : (lexical source).Correct source := by
  unfold lexical
  split
  · rename_i stream lexed
    have lexes := lexesTo_of_lexStream lexed
    simpa [Lexical.Correct, Concrete.Parse.surfaceTokens] using lexes
  · split
    · trivial
    · rename_i bytes read
      split
      · trivial
      · rename_i scalars checked
        split
        · rename_i tokens scanned
          obtain ⟨toks, run, lift⟩ := Option.bind_eq_some_iff.mp scanned
          obtain ⟨file, found, rfl⟩ := Option.map_eq_some_iff.mp read
          obtain ⟨decodes, allowed, -⟩ := checkSource_sound checked
          exact ⟨file, found, scalars, decodes, allowed, mapM_located lift ▸ scan_sound run⟩
        · trivial
  · rename_i issue span notLimit refused
    have refuses := (Bridge.lexStream_refuses source _).mp refused
    unfold Concrete.Interfaces.LexRefuses at refuses
    cases found : source.project.fileAt source.entryFile with
    | none => rw [found] at refuses; cases refuses
    | some file =>
      rw [found] at refuses
      change lexLossless ⟨file.source.toBytes.toArray⟩ source.entryFile = _ at refuses
      have none_ : ¬ ∃ toks, LexesTo source toks := by
        rintro ⟨toks, file', found', lexes⟩
        cases found.symm.trans found'
        exact lexLossless_refuses_not_lexes refuses notLimit toks lexes
      have stop := lexLossless_stop refuses notLimit
      have read : entryBytes source = some ⟨file.source.toBytes.toArray⟩ := by simp [entryBytes, found]
      split
      · rename_i error checked
        rw [read] at checked
        exact ⟨none_, _, read, stop, fun _ => ⟨_, checkSource_error_first (Option.some.inj checked)⟩,
          fun _ => rfl⟩
      · rename_i passed
        refine ⟨none_, _, read, stop, nofun, ?_⟩
        rintro ⟨offset, failed⟩
        obtain ⟨error, checked, -⟩ := checkSource_error_complete failed
        rw [read] at passed
        exact (passed error (congrArg some checked)).elim
  · trivial

/-- The scanner's resource stop, when it makes one: the limit and the first digit past it.
`Driver.Refusals.measured_of_lexStream` states what it measured. -/
def scannerCutoff (source : Source) : Option (Nat × Span) :=
  match lexStream source with
  | .error (.source (.lexical (.digitLimit limit) span)) => some (limit, span)
  | _ => none

theorem scannerCutoff_measured {source : Source} {limit : Nat} {span : Span}
    (cut : scannerCutoff source = some (limit, span)) : DigitLimitMeasured source limit span := by
  unfold scannerCutoff at cut
  split at cut
  · rename_i refused
    cases cut
    exact measured_of_lexStream refused
  · cases cut

end Exhaustive
