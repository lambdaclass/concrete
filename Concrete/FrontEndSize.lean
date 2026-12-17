import Concrete.ElaborationWork
import Concrete.Lex.SourceTokens

/-!
# The sizes the front end hands from stage to stage

Each stage's charge is bounded by the size of its input. These relations bound each of those sizes by the
bytes of the entry file, so that the charges add up over the source:

* `lexed_size`: the tokens of an accepted scan and their payloads (a name's bytes, a number's bits);
* `parsed_program_size`: the surface program an accepted Slice 0 parse decodes to;
* `preparation_size`, `prepared_core_size`: the two inputs of the Core side. The second is not linear in
  the program: the checker's size counts the bits of every local's number, and a program of `n` operands
  has up to `n` numbered temporaries.
-/

namespace Concrete.FrontEndSize
open ConcreteSpec ConcreteSpec.StageInterface ConcreteSpec.StageGrammar
open Concrete.Interfaces Concrete.ElaborationWork
open ConcreteSpec.Core.SourcePathSpan (Project)
open Concrete.Lex (entryBytes decodes_length scalarText_bytes)

/-! ## Tokens -/

/-- `tokenPayload` on the parser-facing token. -/
def surfacePayload : Surface0.TokenValue → Nat
  | .name text => text.utf8ByteSize
  | .integer value .. => value.log2 + 1
  | .fixed .. => 0

/-- One unit for each token and its payload. -/
def tokensSize (tokens : List Surface0.Token) : Nat :=
  (tokens.map fun token => 1 + surfacePayload token.value).sum

theorem tokensSize_append (xs ys : List Surface0.Token) :
    tokensSize (xs ++ ys) = tokensSize xs + tokensSize ys := by
  simp only [tokensSize, List.map_append, List.sum_append]

theorem tokensSize_cons (token : Surface0.Token) (rest : List Surface0.Token) :
    tokensSize (token :: rest) = 1 + surfacePayload token.value + tokensSize rest := rfl

theorem toSurface0_payload (token : SurfaceToken) :
    surfacePayload (toSurface0Token token).value = tokenPayload token.value := by
  obtain ⟨_, value⟩ := token
  cases value <;> rfl

/-- A value in base at most sixteen has at most four bits for each digit. -/
theorem positionalValue_lt {radix : Surface0.Radix} {input digits rest : List Nat}
    (run : Surface0.DigitRun radix input digits rest) : Surface0.positionalValue radix digits < 16 ^ digits.length := by
  have each : ∀ c ∈ digits, (if 97 ≤ c ∧ c ≤ 102 then c - 97 + 10 else c - 48) < 16 := by
    induction run with
    | stop => intro _ member; cases member
    | cons digit _ ih =>
      intro c member
      rcases List.mem_cons.mp member with rfl | later
      · cases radix <;> simp only [Surface0.BaseDigit] at digit <;> split <;> omega
      · exact ih c later
  have base : radix.base ≤ 16 := by cases radix <;> decide
  have fold (value k : Nat) (digits : List Nat)
      (each : ∀ c ∈ digits, (if 97 ≤ c ∧ c ≤ 102 then c - 97 + 10 else c - 48) < 16) (small : value < 16 ^ k) :
      digits.foldl (fun value c => value * radix.base + (if 97 ≤ c ∧ c ≤ 102 then c - 97 + 10 else c - 48)) value <
        16 ^ (k + digits.length) := by
    induction digits generalizing value k with
    | nil => exact small
    | cons c rest ih =>
      rw [List.foldl_cons, List.length_cons, ← Nat.add_assoc, Nat.add_right_comm]
      refine ih _ (k + 1) (fun c member => each c (List.mem_cons_of_mem _ member)) ?_
      have digit := each c List.mem_cons_self
      have scaled : value * radix.base ≤ value * 16 := Nat.mul_le_mul_left _ base
      rw [Nat.pow_succ]
      omega
  have whole := fold 0 0 digits each (by decide)
  rw [Nat.zero_add] at whole
  exact whole

/-- A token costs its spelling: one unit for it and four for each scalar of its payload. -/
theorem tokenizes_size {input lexeme rest : List Nat} {value : Surface0.TokenValue}
    (token : Surface0.Tokenizes input lexeme rest value) : 1 + surfacePayload value ≤ 5 * lexeme.length := by
  have some' : 1 ≤ lexeme.length := List.length_pos_iff.mpr (Lex.token_split token).2
  cases token with
  | @word _ name _ identifier =>
    cases identifier with
    | @intro c _ body _ _ _ =>
      have text := scalarText_bytes (c :: body)
      have word : surfacePayload (Surface0.wordValue (Surface0.scalarText (c :: body))) ≤
          (Surface0.scalarText (c :: body)).utf8ByteSize := by
        unfold Surface0.wordValue
        split
        · exact Nat.le_refl _
        · exact Nat.zero_le _
      simp only [List.length_cons] at *
      omega
  | @integer radix _ digits _ suffix _ _ run accepted =>
    have small := positionalValue_lt run
    have digit : 1 ≤ digits.length := by
      cases digits with
      | nil => exact accepted.elim
      | cons => simp only [List.length_cons]; omega
    have bits : (Surface0.positionalValue radix digits).log2 + 1 ≤ 4 * digits.length := by
      generalize Surface0.positionalValue radix digits = value at small
      by_cases zero : value = 0
      · subst zero
        rw [show Nat.log2 0 = 0 by decide]
        omega
      · rw [show (16 : Nat) = 2 ^ 4 by decide, ← Nat.pow_mul] at small
        exact (Nat.log2_lt zero).mpr small
    simp only [surfacePayload, List.length_append]
    omega
  | string body same =>
    have inside := Lex.stringBody_judged_decoded body
    have whole := congrArg List.length same
    simp only [List.length_cons, List.length_append] at whole inside
    simp only [surfacePayload]
    omega
  | byte literal =>
    cases literal <;> simp only [surfacePayload, List.length_cons, List.length_nil] <;> omega
  | label literal =>
    cases literal
    simp only [surfacePayload, List.length_cons]
    omega
  | punct =>
    simp only [surfacePayload]
    omega

theorem tokenStream_size {fileId : ConcreteSpec.Core.FileId} {pos : ConcreteSpec.Surface0.Position} {scalars : List Nat}
    {tokens : List Surface0.Token} (stream : Surface0.TokenStream fileId pos scalars tokens) :
    tokensSize tokens ≤ 5 * scalars.length := by
  induction stream with
  | eof => exact Nat.zero_le _
  | @cons _ trivia remaining lexeme rest value _ _ token _ ih =>
    have split := congrArg List.length (Lex.token_split token).1
    have one := tokenizes_size token
    simp only [List.length_append] at split ⊢
    simp only [tokensSize_cons]
    omega

/-- **The tokens of an accepted scan and their payloads** are at most five for each byte of the file. -/
theorem lexed_size {source : Source} {stream : TokenStream} (lexed : Lex.lexStream source = .ok stream) :
    tokensSize (Parse.surfaceTokens stream) ≤ 5 * entryBytes source := by
  cases found : source.project.fileAt source.entryFile with
  | none => simp only [Lex.lexStream, found] at lexed; cases lexed
  | some file =>
    obtain ⟨scalars, decodes, _, tokens⟩ := Lex.lex_correct (Parse.lexStream_surfaceTokens_eq found lexed)
    have short := decodes_length decodes
    have size := tokenStream_size tokens
    have bytes : entryBytes source = file.source.bytes.length := by simp [entryBytes, found]
    have same : file.source.toBytes.toArray.toList.length = file.source.bytes.length :=
      List.length_map _
    change _ ≤ file.source.toBytes.toArray.toList.length at short
    omega

/-- The payloads of the parser's tokens, and their number. -/
theorem parserView_size (stream : TokenStream) :
    stream.tokens.size + (stream.parserView.tokens.toList.map fun token => tokenPayload token.value).sum =
      tokensSize (Parse.surfaceTokens stream) := by
  have size : stream.tokens.size = stream.parserView.tokens.toList.length := by simp [TokenStream.parserView]
  rw [size]
  unfold Parse.surfaceTokens tokensSize
  induction stream.parserView.tokens.toList with
  | nil => rfl
  | cons token rest ih =>
    simp only [List.length_cons, List.map_cons, List.sum_cons, toSurface0_payload]
    omega

/-! ## The surface program -/

mutual
  private theorem exprDerives_size {tokens : List Surface0.Token} {expr : Surface0.Expr} :
      Surface0.ExprDerives tokens expr → exprSize expr ≤ tokensSize tokens
    | .expr head tail => by
      have first := atomDerives_size head
      have rest := tailDerives_size tail
      rw [tokensSize_append]
      omega

  private theorem tailDerives_size {lhs expr : Surface0.Expr} {tokens : List Surface0.Token} :
      Surface0.TailDerives lhs tokens expr → exprSize expr ≤ exprSize lhs + tokensSize tokens
    | .nil _ => Nat.le_add_right _ _
    | .more head tail => by
      have first := atomDerives_size head
      have rest := tailDerives_size tail
      simp only [exprSize] at rest
      rw [tokensSize_cons, tokensSize_append]
      omega

  private theorem atomDerives_size {tokens : List Surface0.Token} {expr : Surface0.Expr} :
      Surface0.AtomDerives tokens expr → exprSize expr ≤ tokensSize tokens
    | .integer .. => Nat.le_refl _
    | .local .. => Nat.le_refl _
    | .group _ _ inner => by
      have inside := exprDerives_size inner
      rw [tokensSize_cons, tokensSize_append]
      omega
end

private theorem bodyDerives_size {tokens : List Surface0.Token} {body : List Surface0.Statement}
    (h : Surface0.BodyDerives tokens body) : bodySize body ≤ tokensSize tokens := by
  induction h with
  | nil => exact Nat.zero_le _
  | ret _ _ expr _ ih =>
    have value := exprDerives_size expr
    simp only [bodySize, List.map_cons, List.sum_cons, statementSize] at *
    simp only [tokensSize_cons, tokensSize_append]
    omega
  | @bind _ _ _ _ name _ binder _ _ _ _ expr _ ih =>
    have value := exprDerives_size expr
    simp only [bodySize, List.map_cons, List.sum_cons, statementSize] at *
    simp only [tokensSize_cons, tokensSize_append]
    change 1 + name.utf8ByteSize + _ + _ ≤ 1 + _ + (1 + name.utf8ByteSize + _) + _ + _ + _
    omega

private theorem programDerives_size {tokens : List Surface0.Token} {program : Surface0.Program}
    (h : Surface0.Derives tokens program) : bodySize program.body ≤ tokensSize tokens := by
  cases h with
  | main _ _ _ _ _ _ _ _ body =>
    have size := bodyDerives_size body
    simp only [tokensSize_append]
    omega

/-- **The surface program of an accepted Slice 0 parse** is no larger than its tokens and their payloads. -/
theorem parsed_program_size {stream : TokenStream} {pending : AdmissionInput (sliceLanguage slice0)}
    {ast : Parsed ((sliceGrammar slice0).value (sliceGrammar slice0).start)}
    (parsed : (parserEntry (sliceParser slice0) (sliceParser_nonExhausted slice0)).run stream = .ok ast)
    (elaborated : IntegratedCore.elaborate slice0 ast = .ok pending) :
    ∃ program, pending = .pending ast.source.project (.zero program) rfl ∧
      bodySize program.body ≤ tokensSize (Parse.surfaceTokens stream) := by
  obtain ⟨program, same, _⟩ := elaborate_size elaborated
  have here : ast.source.slice = slice0 := by
    by_cases here : ast.source.slice = slice0
    · exact here
    · simp only [IntegratedCore.elaborate, here, ↓reduceIte] at elaborated
      cases elaborated
  have ran := (parserEntry_run_eq_ok_iff _ _ _ _).mp parsed
  have origin := (parserEngine_ok_sound (sliceParser slice0) stream.parserView ast ran).1
  obtain ⟨_, _, tree, found, isTree, decoded, derived, _⟩ :=
    earlyParser_slice0_decodes (sliceParser slice0) stream.parserView ast (origin ▸ here) ran
  refine ⟨program, same, ?_⟩
  obtain ⟨source, value⟩ := ast
  cases isTree
  rw [IntegratedCore.elaborate_slice0_inl source tree here] at elaborated
  unfold Elab.surfaceProgram at elaborated
  rw [decoded, same] at elaborated
  cases elaborated
  exact programDerives_size derived

/-! ## The Core side -/

/-- What the sealed size of a Slice 0 preparation is; its two functions are private there. -/
private theorem preparation_size_eq : ∃ (statement : Surface0.Statement → Nat) (expr : Surface0.Expr → Nat),
    (∀ (project : Project) (program : Surface0.Program),
      (AdmissionInput.pending (language := sliceLanguage slice0) project (.zero program) rfl).preparationWorkSize =
        1 + (program.body.map statement).sum) ∧
    (∀ binding span, statement (.bind binding span) = 1 + binding.name.utf8ByteSize + expr binding.rhs) ∧
    (∀ value span, statement (.ret value span) = 1 + expr value) ∧
    (∀ value suffix span, expr (.integer value suffix span) = 1) ∧
    (∀ name span, expr (.local name span) = 1 + name.utf8ByteSize) ∧
    (∀ left right span, expr (.add left right span) = 1 + expr left + expr right) :=
  ⟨_, _, fun _ _ => rfl, fun _ _ => rfl, fun _ _ => rfl, fun _ _ _ => rfl, fun _ _ => rfl, fun _ _ _ => rfl⟩

/-- The sealed preparation size counts a number as one unit; here its bits count too. -/
private theorem budget_le (body : List Surface0.Statement) :
    SurfacePreparation.body0Budget body ≤ 1 + 1200 * bodySize body := by
  have expr (e : Surface0.Expr) : SurfacePreparation.expr0Budget e ≤ 33 * exprSize e := by
    induction e <;> simp only [SurfacePreparation.expr0Budget, exprSize] <;> omega
  induction body with
  | nil => decide
  | cons statement rest ih =>
    cases statement with
    | bind binding =>
      have rhs := expr binding.rhs
      simp only [SurfacePreparation.body0Budget, SurfacePreparation.declarationReservationWork, bodySize,
        List.map_cons, List.sum_cons, statementSize] at *
      omega
    | ret value =>
      have rhs := expr value
      simp only [SurfacePreparation.body0Budget, bodySize, List.map_cons, List.sum_cons, statementSize] at *
      omega

theorem preparation_size (project : Project) (program : Surface0.Program) :
    (AdmissionInput.pending (language := sliceLanguage slice0) project (.zero program) rfl).preparationWorkSize ≤
      1 + bodySize program.body := by
  obtain ⟨statement, expr, whole, bind, ret, integer, name, add⟩ := preparation_size_eq
  have small (e : Surface0.Expr) : expr e ≤ exprSize e := by
    induction e <;> simp only [integer, name, add, exprSize] <;> omega
  rw [whole]
  induction program.body with
  | nil => exact Nat.le_refl _
  | cons first rest ih =>
    cases first with
    | bind binding =>
      have rhs := small binding.rhs
      simp only [bodySize, List.map_cons, List.sum_cons, statementSize, bind] at *
      omega
    | ret value =>
      have rhs := small value
      simp only [bodySize, List.map_cons, List.sum_cons, statementSize, ret] at *
      omega

private theorem literals_size (program : Surface0.Program) :
    literalWidths (SurfacePreparation.programLiterals program) ≤ bodySize program.body := by
  have append (xs ys : List (Nat × Surface0.Span)) :
      literalWidths (xs ++ ys) = literalWidths xs + literalWidths ys := by
    simp only [literalWidths, List.map_append, List.sum_append]
  have expr (e : Surface0.Expr) : literalWidths (SurfacePreparation.exprLiterals e) ≤ exprSize e := by
    induction e with
    | integer => simp only [literalWidths, SurfacePreparation.exprLiterals, exprSize, List.map_cons, List.map_nil, List.sum_cons, List.sum_nil]; omega
    | «local» => exact Nat.zero_le _
    | add => simp only [SurfacePreparation.exprLiterals, append, exprSize]; omega
  unfold SurfacePreparation.programLiterals
  induction program.body with
  | nil => exact Nat.zero_le _
  | cons statement rest ih =>
    cases statement with
    | bind binding =>
      have rhs := expr binding.rhs
      simp only [SurfacePreparation.bodyLiterals, append, bodySize, List.map_cons, List.sum_cons, statementSize] at *
      omega
    | ret value =>
      have rhs := expr value
      simp only [SurfacePreparation.bodyLiterals, bodySize, List.map_cons, List.sum_cons, statementSize]
      omega

/-- **The prepared Core input**: the size the checker's bounds are stated in, from the size `n` of the
surface program. The logarithm is the width of a local's number. -/
theorem prepared_core_size {project : Project} {program : Surface0.Program} {core : CoreInput (sliceLanguage slice0)}
    (prepared : (AdmissionInput.pending (language := sliceLanguage slice0) project (.zero program) rfl).prepare = .ok core) :
    core.admissionWorkSize ≤ 66 + (1200 * bodySize program.body + 4) *
      (3 * ((1200 * bodySize program.body + 3).log2 + 1) + 2) + bodySize program.body := by
  rw [AdmissionInput.prepare_pending_zero] at prepared
  cases ran : SurfacePreparation.prepareSurface0 program .admission with
  | error => rw [ran] at prepared; cases prepared
  | ok body =>
    rw [ran] at prepared
    cases prepared
    have rows : body.bindings.length ≤ 1200 * bodySize program.body + 3 := by
      have rows := SurfacePreparation.prepareSurface0Work_result_rows program
      rw [show (SurfacePreparation.prepareSurface0Work program).result = .ok body from ran] at rows
      change body.bindings.length ≤ _ at rows
      have cost := SurfacePreparation.prepareSurface0_work_le program
      have budget := budget_le program.body
      omega
    have size := AdmissionView.workSize_zero body (SurfacePreparation.prepareSurface0_keysCovered program ran)
    rw [(SurfacePreparation.prepareSurface0_spec program .admission ran).2.2] at size
    have literals := literals_size program
    change (AdmissionView.zero body).workSize ≤ _
    refine Nat.le_trans size ?_
    have wide : body.bindings.length.log2 ≤ (1200 * bodySize program.body + 3).log2 := by
      by_cases none : body.bindings.length = 0
      · rw [none, show Nat.log2 0 = 0 by decide]; exact Nat.zero_le _
      · exact (Nat.le_log2 (by omega)).mpr (Nat.le_trans (Nat.log2_self_le none) rows)
    have product : (body.bindings.length + 1) * (3 * (body.bindings.length.log2 + 1) + 2) ≤
        (1200 * bodySize program.body + 4) * (3 * ((1200 * bodySize program.body + 3).log2 + 1) + 2) :=
      Nat.mul_le_mul (by omega) (by omega)
    omega

end Concrete.FrontEndSize
