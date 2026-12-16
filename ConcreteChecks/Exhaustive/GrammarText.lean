import ConcreteChecks.Exhaustive.GrammarDerives
import ConcreteChecks.Exhaustive.Space
import Concrete.Driver.Refusals

/-!
# The text of an enumerated program, and the enumeration theorem

`Program.text` (`Grammar.lean`) is the canonical printing: the spelling of each token, laid out by
`Exhaustive.layout` (the layout of every text the harness compiles). Over an alphabet whose names are identifiers and
whose tokens are within the scanner's digit limit (`Alphabet.Readable`):

* `text_parses`: the registered lexer (`Concrete.Lex.lexStream`) and the registered slice-0 parser
  accept the text, and the tree they return reads as the same program;
* `text_injective`: two programs with one text are equal;
* `enumeration_correct`: the statement about the enumeration, for every bound, over an alphabet that
  also lists no name or literal twice (`Alphabet.Distinct`);
* `grammar_cases`, `grammar_cases_correct`: the cases the harness runs (`Space.cases`) are that
  enumeration over `slice0Alphabet`, once on each route.

These are theorems about which texts are enumerated. The harness's comparison of the built
programs with the specification is a test and proves nothing.
-/

namespace Exhaustive.Grammar

open ConcreteSpec ConcreteSpec.StageInterface ConcreteSpec.StageGrammar ConcreteSpec.Surface0
open ConcreteSpec.Core.SourcePathSpan

/-! ## Definitions the proofs unfold

Each holds by `rfl`. Unfolding the definition by name would make this module export its equation
lemmas, which its own module owns (ISS-0085, `scripts/checks/compiler/import_fidelity.sh`). -/

private theorem whitespace_iff {c : Nat} : Whitespace c ↔ c = 32 ∨ c = 9 ∨ c = 10 ∨ c = 13 := .rfl

private theorem identContinue_iff {c : Nat} : IdentContinue c ↔
    ((65 ≤ c ∧ c ≤ 90) ∨ (97 ≤ c ∧ c ≤ 122) ∨ c = 95) ∨ (48 ≤ c ∧ c ≤ 57) := .rfl

private theorem decimalDigit_iff {c : Nat} : BaseDigit .decimal c ↔ 48 ≤ c ∧ c ≤ 57 := .rfl

private theorem decimalValue_eq (digits : List Nat) : positionalValue .decimal digits =
    digits.foldl (fun value c => value * 10 +
      (if 97 ≤ c ∧ c ≤ 102 then c - 97 + 10 else c - 48)) 0 := rfl

private theorem surfaceTokens_eq (stream : TokenStream) :
    Concrete.Parse.surfaceTokens stream = stream.parserView.tokens.toList.map toSurface0Token := rfl

/-! ## Names and literals the lexer reads back -/

/-- The Unicode scalars of a text. -/
def scalars (s : String) : List Nat := s.toList.map Char.toNat

private theorem scalars_append (s t : String) : scalars (s ++ t) = scalars s ++ scalars t := by
  simp [scalars]

private theorem scalars_length (s : String) : (scalars s).length = s.length := by
  simp [scalars, String.length_toList]

private theorem scalarText_scalars (s : String) : scalarText (scalars s) = s := by
  simp [scalarText, scalars, Function.comp_def]

/-- `x` is an identifier of the lexer and no reserved word, and not longer than the digit limit (which
keeps every token of a text within that limit; it is no limit of the language). -/
def IsName (x : String) : Prop :=
  (match scalars x with
    | [] => False
    | c :: cs => IdentStart c ∧ ∀ d ∈ cs, IdentContinue d) ∧
  wordTokens.find? (fun entry => entry.1 == x) = none ∧
  x.length ≤ Concrete.Lex.integerDigitLimit

instance (x : String) : Decidable (IsName x) := by
  unfold IsName
  have : Decidable (match scalars x with
    | [] => False
    | c :: cs => IdentStart c ∧ ∀ d ∈ cs, IdentContinue d) := by split <;> infer_instance
  infer_instance

/-- Every name is an identifier, and every literal's spelling is within the scanner's digit limit. -/
structure Alphabet.Readable (A : Alphabet) : Prop where
  entries : ∀ x ∈ A.entries, IsName x
  locals : ∀ x ∈ A.locals, IsName x
  literals : ∀ l ∈ A.literals, (spell (.integer l.1 .decimal l.2)).length ≤ Concrete.Lex.integerDigitLimit

/-! ## One token -/

/-- The end of the text, or a whitespace scalar. -/
private def Break (rest : List Nat) : Prop := ∀ c cs, rest = c :: cs → Whitespace c

private theorem Break.not_continue {rest : List Nat} (h : Break rest) :
    ∀ c cs, rest = c :: cs → ¬ IdentContinue c := by
  intro c cs eq
  have := h c cs eq
  rcases this with rfl | rfl | rfl | rfl <;> decide

/-- `v`'s spelling is one ASCII token with the value `v` wherever whitespace or the end follows. -/
private structure Reads (v : StageInterface.TokenValue) : Prop where
  start : ∀ rest c cs, scalars (spell v) ++ rest = c :: cs → ¬ Whitespace c ∧ c ≠ 47
  nonempty : scalars (spell v) ≠ []
  ascii : ∀ c ∈ scalars (spell v), 0 < c ∧ c < 128
  short : (scalars (spell v)).length ≤ Concrete.Lex.integerDigitLimit
  token : ∀ rest, Break rest →
    Tokenizes (scalars (spell v) ++ rest) (scalars (spell v)) rest (toSurface0TokenValue v)

private theorem identBody {body rest : List Nat} (h : ∀ c ∈ body, IdentContinue c) (stop : Break rest) :
    IdentBody (body ++ rest) body rest := by
  induction body with
  | nil => exact .stop rest stop.not_continue
  | cons c body ih => exact .cons (h c (by simp)) (ih fun d hd => h d (by simp [hd]))

private theorem continue_range {c : Nat} (h : IdentContinue c) : 48 ≤ c ∧ c ≤ 122 := by
  rw [identContinue_iff] at h; omega

/-- A word: an identifier, or a fixed word of the token ballot. -/
private theorem reads_word {v : StageInterface.TokenValue} {c : Nat} {cs : List Nat}
    (spelling : scalars (spell v) = c :: cs) (start : IdentStart c) (body : ∀ d ∈ cs, IdentContinue d)
    (short : (spell v).length ≤ Concrete.Lex.integerDigitLimit)
    (value : wordValue (spell v) = toSurface0TokenValue v) : Reads v where
  start := by
    rw [spelling]
    rintro rest d ds ⟨⟩
    have := continue_range (.inl start)
    rw [whitespace_iff]; omega
  nonempty := by simp [spelling]
  ascii := by
    rw [spelling]
    intro d hd
    have : IdentContinue d := by
      rcases List.mem_cons.mp hd with rfl | hd
      · exact .inl start
      · exact body d hd
    have := continue_range this
    omega
  short := by rwa [scalars_length]
  token rest stop := by
    have := Tokenizes.word (.intro start (identBody body stop))
    rwa [← List.cons_append, ← spelling, scalarText_scalars, value] at this

private theorem table_ascii : ∀ token ∈ punctuationScalars, ∀ c ∈ token, ¬ Whitespace c := by decide

private theorem reads_punct {v : StageInterface.TokenValue} {kind : Surface0.Terminal}
    (member : (spell v, kind) ∈ punctuation)
    (start : ∀ c ∈ scalars (spell v), 0 < c ∧ c < 128 ∧ ¬ Whitespace c ∧ c ≠ 47)
    (nonempty : scalars (spell v) ≠ []) (short : (scalars (spell v)).length ≤ 2)
    (value : toSurface0TokenValue v = .fixed kind (punctuation_fixed member)) : Reads v where
  start := by
    intro rest c cs eq
    cases h : scalars (spell v) with
    | nil => exact absurd h nonempty
    | cons d ds =>
      rw [h] at eq
      cases eq
      have := start c (by simp [h])
      exact this.2.2
  nonempty := nonempty
  ascii c hc := ⟨(start c hc).1, (start c hc).2.1⟩
  short := Nat.le_trans short (by decide)
  token rest stop := by
    rw [value]
    have member' : (scalarText (scalars (spell v)), kind) ∈ punctuation := by
      rwa [scalarText_scalars]
    refine .punct (.some (List.mem_map.mpr ⟨_, member, rfl⟩) nonempty rfl ?_) member'
    intro other ho tail eq
    change scalars (spell v) ++ rest = other ++ tail at eq
    change other.length ≤ (scalars (spell v)).length
    refine Nat.le_of_not_lt fun longer => ?_
    -- The entry would contain the scalar after the spelling, which is whitespace.
    obtain ⟨more, rfl, split⟩ | ⟨more, same, split⟩ := List.append_eq_append_iff.mp eq
    · cases more with
      | nil => simp at longer
      | cons c more => exact table_ascii _ ho c (by simp) (stop c _ split)
    · rw [same, List.length_append] at longer; omega

/-! ## Decimal literals -/

private theorem digits_facts (n : Nat) :
    (∀ c ∈ (Nat.toDigits 10 n).map Char.toNat, BaseDigit .decimal c) ∧
      positionalValue .decimal ((Nat.toDigits 10 n).map Char.toNat) = n ∧
      (n ≠ 0 → ∃ c cs, (Nat.toDigits 10 n).map Char.toNat = c :: cs ∧ c ≠ 48) := by
  induction n using Nat.strongRecOn with
  | ind n ih =>
    by_cases small : n < 10
    · rw [Nat.toDigits_of_lt_base small]
      simp only [List.map_cons, List.map_nil, Nat.toNat_digitChar_of_lt_ten small]
      refine ⟨by simp [decimalDigit_iff]; omega, ?_, fun _ => ⟨_, _, rfl, by omega⟩⟩
      simp only [decimalValue_eq, List.foldl_cons, List.foldl_nil]
      split <;> omega
    · have last : n % 10 < 10 := Nat.mod_lt _ (by decide)
      rw [Nat.toDigits_of_base_le (by decide) (by omega)]
      obtain ⟨digits, value, first⟩ := ih (n / 10) (by omega)
      simp only [List.map_append, List.map_cons, List.map_nil, Nat.toNat_digitChar_of_lt_ten last]
      refine ⟨?_, ?_, fun _ => ?_⟩
      · intro c hc
        rcases List.mem_append.mp hc with hc | hc
        · exact digits c hc
        · simp only [List.mem_singleton] at hc; subst hc; simp [decimalDigit_iff]; omega
      · rw [decimalValue_eq] at value ⊢
        rw [List.foldl_append, value]
        simp only [List.foldl_cons, List.foldl_nil]
        split <;> omega
      · obtain ⟨c, cs, eq, ne⟩ := first (by omega)
        exact ⟨c, cs ++ _, by rw [eq]; rfl, ne⟩

private theorem digits_accepted (n : Nat) :
    DigitsAccepted .decimal ((Nat.toDigits 10 n).map Char.toNat) := by
  by_cases zero : n = 0
  · subst zero; decide
  · obtain ⟨c, cs, eq, ne⟩ := (digits_facts n).2.2 zero
    rw [eq]
    unfold DigitsAccepted
    split <;> simp_all

private theorem digitRun {digits rest : List Nat} (h : ∀ c ∈ digits, BaseDigit .decimal c)
    (stop : ∀ c cs, rest = c :: cs → ¬ BaseDigit .decimal c) :
    DigitRun .decimal (digits ++ rest) digits rest := by
  induction digits with
  | nil => exact .stop rest stop
  | cons c digits ih => exact .cons (h c (by simp)) (ih fun d hd => h d (by simp [hd]))

private def suffixScalars : Option IntTy → List Nat
  | some ty => intTySpelling ty
  | none => []

private theorem scalars_integer (n : Nat) (suffix : Option IntTy) :
    scalars (spell (.integer n .decimal suffix)) =
      (Nat.toDigits 10 n).map Char.toNat ++ suffixScalars suffix := by
  have : ∀ ty, scalars (suffixText ty) = intTySpelling ty := by intro ty; cases ty <;> decide
  cases suffix with
  | none => simp [spell, scalars, suffixScalars, Nat.toList_repr]
  | some ty => simp [spell, scalars_append, suffixScalars, this]; simp [scalars, Nat.toList_repr]

private theorem reads_integer (n : Nat) (suffix : Option IntTy)
    (short : (spell (.integer n .decimal suffix)).length ≤ Concrete.Lex.integerDigitLimit) :
    Reads (.integer n .decimal suffix) := by
  obtain ⟨digits, value, -⟩ := digits_facts n
  have accepted := digits_accepted n
  have spelling := scalars_integer n suffix
  generalize (Nat.toDigits 10 n).map Char.toNat = ds at digits value accepted spelling
  have suffixFacts : (∀ c ∈ suffixScalars suffix, IdentContinue c) ∧
      (∀ c cs, suffixScalars suffix = c :: cs → ¬ BaseDigit .decimal c) ∧
      SuffixAccepted (suffixScalars suffix) suffix := by
    rcases suffix with _ | ty
    · exact ⟨by simp [suffixScalars], by simp [suffixScalars], .inl ⟨rfl, rfl⟩⟩
    · cases ty <;> exact ⟨by decide, by rintro c cs ⟨⟩; decide, by simp [suffixScalars, SuffixAccepted]⟩
  obtain ⟨body, stop, suffixed⟩ := suffixFacts
  have range : ∀ c ∈ ds ++ suffixScalars suffix, 48 ≤ c ∧ c ≤ 122 := by
    intro c hc
    rcases List.mem_append.mp hc with hc | hc
    · have := digits c hc; rw [decimalDigit_iff] at this; omega
    · exact continue_range (body c hc)
  have nonempty : ds ≠ [] := by rintro rfl; exact accepted
  refine ⟨?_, ?_, ?_, by rwa [scalars_length], ?_⟩
  · intro rest c cs eq
    obtain ⟨d, ds', rfl⟩ := List.exists_cons_of_ne_nil nonempty
    rw [spelling] at eq
    cases eq
    have := range c (by simp)
    rw [whitespace_iff]; omega
  · simp [spelling, nonempty]
  · intro c hc; rw [spelling] at hc; have := range c hc; omega
  · intro rest breaks
    have token := Tokenizes.integer (radix := .decimal) (digitInput := ds ++ (suffixScalars suffix ++ rest))
      (digitRun digits (by
        intro c cs eq
        cases h : suffixScalars suffix with
        | nil =>
          rw [h] at eq
          rcases breaks c cs eq with rfl | rfl | rfl | rfl <;> decide
        | cons d tail => rw [h] at eq; cases eq; exact stop c tail h))
      accepted (identBody body breaks) suffixed
    rw [value] at token
    rw [spelling, List.append_assoc]
    exact token

/-! ## The tokens of a program -/

private theorem reads_name {x : String} (h : IsName x) : Reads (.name x) := by
  obtain ⟨letters, free, short⟩ := h
  cases eq : scalars x with
  | nil => rw [eq] at letters; exact letters.elim
  | cons c cs =>
    rw [eq] at letters
    refine reads_word (v := .name x) eq letters.1 letters.2 short ?_
    unfold wordValue
    split
    · rfl
    · rename_i entry found
      exact absurd (found.symm.trans free) (by simp)

private theorem reads_fixed : ∀ v ∈ ([fixed .fn, fixed .let_, fixed .return_, fixed .u8, fixed .lparen,
    fixed .rparen, fixed .lbrace, fixed .rbrace, fixed .arrow, fixed .colon, fixed .equal, fixed .semi,
    fixed .plus] : List StageInterface.TokenValue), Reads v := by
  simp only [List.mem_cons, List.not_mem_nil, or_false]
  rintro v (rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl)
  · exact reads_word (c := 102) (cs := [110]) (by decide) (by decide) (by decide) (by decide) (by decide)
  · exact reads_word (c := 108) (cs := [101, 116]) (by decide) (by decide) (by decide) (by decide) (by decide)
  · exact reads_word (c := 114) (cs := [101, 116, 117, 114, 110]) (by decide) (by decide) (by decide)
      (by decide) (by decide)
  · exact reads_word (c := 117) (cs := [56]) (by decide) (by decide) (by decide) (by decide) (by decide)
  all_goals exact reads_punct (by decide) (by decide) (by decide) (by decide) rfl

variable {A : Alphabet}

private theorem reads_kind (kind : Surface0.Terminal) (plain : StageInterface.Terminal.HasPayload kind = false)
    (h : fixed kind plain ∈ ([fixed .fn, fixed .let_, fixed .return_, fixed .u8, fixed .lparen,
      fixed .rparen, fixed .lbrace, fixed .rbrace, fixed .arrow, fixed .colon, fixed .equal, fixed .semi,
      fixed .plus] : List StageInterface.TokenValue) := by simp) : Reads (fixed kind plain) :=
  reads_fixed _ h

private theorem leaf_reads (h : A.Readable) (l : Leaf) (hl : A.AtomIn (.leaf l)) : Reads l.value := by
  cases l with
  | integer n suffix =>
    rw [Alphabet.AtomIn] at hl
    exact reads_integer n suffix (h.literals (n, suffix) hl)
  | name x =>
    rw [Alphabet.AtomIn] at hl
    exact reads_name (h.locals x hl)

mutual
  private theorem atom_reads (h : A.Readable) : ∀ a : Atom, A.AtomIn a → ∀ v ∈ a.values, Reads v
    | .leaf l, ha => by
      intro v hv
      rw [Atom.values, List.mem_singleton] at hv
      exact hv ▸ leaf_reads h l ha
    | .group e, ha => by
      simp only [Alphabet.AtomIn] at ha
      have := expr_reads h e ha
      simp only [Atom.values, List.mem_cons, List.mem_append, List.not_mem_nil, or_false]
      rintro v (rfl | hv | rfl)
      · exact reads_kind .lparen rfl
      · exact this v hv
      · exact reads_kind .rparen rfl
  private theorem expr_reads (h : A.Readable) : ∀ e : Expr, A.ExprIn e → ∀ v ∈ e.values, Reads v
    | .atom a, he => by
      simp only [Alphabet.ExprIn] at he
      simpa [Expr.values] using atom_reads h a he
    | .more a e, he => by
      simp only [Alphabet.ExprIn] at he
      have ha := atom_reads h a he.1
      have he := expr_reads h e he.2
      simp only [Expr.values, List.mem_cons, List.mem_append]
      rintro v (hv | rfl | hv)
      · exact ha v hv
      · exact reads_kind .plus rfl
      · exact he v hv
end

private theorem statement_reads (h : A.Readable) (s : Statement) (hs : A.StatementIn s) :
    ∀ v ∈ s.values, Reads v := by
  cases s with
  | ret e =>
    have := expr_reads h e hs
    simp only [Statement.values, List.mem_cons, List.mem_append, List.not_mem_nil, or_false]
    rintro v (rfl | hv | rfl)
    · exact reads_kind .return_ rfl
    · exact this v hv
    · exact reads_kind .semi rfl
  | bind x e =>
    have := expr_reads h e hs.2
    simp only [Statement.values, List.mem_cons, List.mem_append, List.not_mem_nil, or_false]
    rintro v (rfl | rfl | rfl | rfl | rfl | hv | rfl)
    · exact reads_kind .let_ rfl
    · exact reads_name (h.locals x hs.1)
    · exact reads_kind .colon rfl
    · exact reads_kind .u8 rfl
    · exact reads_kind .equal rfl
    · exact this v hv
    · exact reads_kind .semi rfl

private theorem program_reads (h : A.Readable) {p : Program} (hp : A.ProgramIn p) :
    ∀ v ∈ p.values, Reads v := by
  simp only [Program.values, bodyValues, List.mem_cons, List.mem_append, List.mem_flatMap,
    List.not_mem_nil, or_false]
  rintro v (rfl | rfl | rfl | rfl | rfl | rfl | rfl | ⟨s, hs, hv⟩ | rfl)
  · exact reads_kind .fn rfl
  · exact reads_name (h.entries _ hp.1)
  · exact reads_kind .lparen rfl
  · exact reads_kind .rparen rfl
  · exact reads_kind .arrow rfl
  · exact reads_kind .u8 rfl
  · exact reads_kind .lbrace rfl
  · exact statement_reads h s (hp.2 s hs) v hv
  · exact reads_kind .rbrace rfl

/-! ## The whole text -/

/-- Every separator is whitespace, and only the first is empty. -/
private theorem separator_facts (prev : Option String) (next : String) :
    (∀ c ∈ scalars (separator prev next), Whitespace c) ∧
      (prev.isSome → scalars (separator prev next) ≠ []) := by
  have space : (∀ c ∈ scalars " ", Whitespace c) ∧ scalars " " ≠ [] := by decide
  have line : (∀ c ∈ scalars "\n", Whitespace c) ∧ scalars "\n" ≠ [] := by decide
  have indent : (∀ c ∈ scalars "\n    ", Whitespace c) ∧ scalars "\n    " ≠ [] := by decide
  unfold separator
  split
  · exact ⟨by simp [scalars], by simp⟩
  · split
    · exact ⟨line.1, fun _ => line.2⟩
    · exact ⟨indent.1, fun _ => indent.2⟩
  · split
    · exact ⟨line.1, fun _ => line.2⟩
    · exact ⟨indent.1, fun _ => indent.2⟩
  · exact ⟨space.1, fun _ => space.2⟩

private theorem layout_nil (prev : Option String) : scalars (layout prev []) = [10] := by
  change scalars "\n" = [10]
  decide

private theorem layout_cons (prev : Option String) (t : String) (ts : List String) :
    scalars (layout prev (t :: ts)) =
      scalars (separator prev t) ++ (scalars t ++ scalars (layout (some t) ts)) := by
  simp [layout, scalars_append]

private theorem layout_break (t : String) (ts : List String) : Break (scalars (layout (some t) ts)) := by
  intro c cs eq
  cases ts with
  | nil =>
    have : scalars (layout (some t) []) = [10] := layout_nil _
    rw [this] at eq
    cases eq
    decide
  | cons u us =>
    rw [layout_cons] at eq
    have ⟨white, nonempty⟩ := separator_facts (some t) u
    cases h : scalars (separator (some t) u) with
    | nil => exact absurd h (nonempty rfl)
    | cons d ds =>
      rw [h] at eq
      cases eq
      exact white c (by simp [h])

private theorem trivia_run {space rest : List Nat} (white : ∀ c ∈ space, Whitespace c)
    (stop : ∀ c cs, rest = c :: cs → ¬ Whitespace c ∧ c ≠ 47) : Trivia (space ++ rest) rest := by
  induction space with
  | nil =>
    refine .stop rest (fun c cs eq => (stop c cs eq).1) ?_
    intro cs eq
    exact (stop 47 _ eq).2 rfl
  | cons c space ih => exact .whitespace (white c (by simp)) (ih fun d hd => white d (by simp [hd]))

private theorem layout_stream (file : Core.FileId) : ∀ (values : List StageInterface.TokenValue)
    (prev : Option String) (pos : Surface0.Position), (∀ v ∈ values, Reads v) →
    ∃ tokens, Surface0.TokenStream file pos (scalars (layout prev (values.map spell))) tokens ∧
      tokens.map (·.value) = values.map toSurface0TokenValue
  | [], prev, pos, _ => by
    refine ⟨[], .eof ?_, rfl⟩
    rw [List.map_nil, layout_nil]
    exact trivia_run (space := [10]) (rest := []) (by simp [whitespace_iff]) (by simp)
  | v :: values, prev, pos, reads => by
    have read := reads v (by simp)
    obtain ⟨tokens, stream, eq⟩ := layout_stream file values (some (spell v))
      ((scalars (spell v)).foldl Position.advance
        ((scalars (separator prev (spell v))).foldl Position.advance pos))
      (fun w hw => reads w (by simp [hw]))
    rw [List.map_cons, layout_cons]
    exact ⟨_, .cons (trivia_run (separator_facts prev _).1 (read.start _))
      (read.token _ (layout_break _ _)) stream, by rw [List.map_cons, eq, List.map_cons]⟩

private theorem layout_ascii : ∀ (values : List StageInterface.TokenValue) (prev : Option String),
    (∀ v ∈ values, Reads v) → ∀ c ∈ scalars (layout prev (values.map spell)), 0 < c ∧ c < 128
  | [], prev, _ => by
    simp [layout_nil]
  | v :: values, prev, reads => by
    rw [List.map_cons, layout_cons]
    intro c hc
    rcases List.mem_append.mp hc with hc | hc
    · rcases (separator_facts prev _).1 c hc with rfl | rfl | rfl | rfl <;> decide
    · rcases List.mem_append.mp hc with hc | hc
      · exact (reads v (by simp)).ascii c hc
      · exact layout_ascii values _ (fun w hw => reads w (by simp [hw])) c hc

/-- ASCII text encodes to its scalars, one byte each. -/
private theorem decodes_ascii {s : String} (ascii : ∀ c ∈ scalars s, c < 128) :
    Utf8.Decodes s.toUTF8.data.toList (scalars s) := by
  have bytes : s.toUTF8.data.toList = s.toList.flatMap String.utf8EncodeChar := by
    conv => lhs; rw [← String.ofList_toList (s := s)]
    change (String.ofList s.toList).toByteArray.data.toList = _
    rw [String.toByteArray_ofList]
    simp [List.utf8Encode]
  rw [bytes, scalars]
  rw [scalars] at ascii
  generalize s.toList = chars at ascii
  induction chars with
  | nil => exact .nil
  | cons c cs ih =>
    have small : c.toNat < 128 := ascii _ (by simp)
    have value : c.val.toNat = c.toNat := rfl
    have size : c.utf8Size = 1 := by
      unfold Char.utf8Size
      rw [ite_eq_left]
      rw [UInt32.le_iff_toNat_le]
      change c.toNat ≤ 127
      omega
    rw [List.flatMap_cons, String.utf8EncodeChar_eq_singleton size, List.map_cons]
    refine .cons ?_ (ih fun d hd => ascii d (by simp at hd ⊢; exact .inr hd))
    have byte : c.val.toUInt8.toNat = c.toNat := by
      rw [UInt32.toNat_toUInt8, value]; omega
    refine ⟨(Utf8.one_iff _).mpr (by omega), byte.symm⟩

/-- No run free of whitespace is longer than the longest token. -/
private def ShortRuns (text : List Nat) : Prop :=
  ∀ run, run <:+: text → (∀ c ∈ run, ¬ Whitespace c) → run.length ≤ Concrete.Lex.integerDigitLimit

private theorem shortRuns_white {space rest : List Nat} (white : ∀ c ∈ space, Whitespace c)
    (short : ShortRuns rest) : ShortRuns (space ++ rest) := by
  induction space with
  | nil => exact short
  | cons c space ih =>
    intro run infix_ free
    rcases List.infix_cons_iff.mp infix_ with pre | later
    · cases run with
      | nil => exact Nat.zero_le _
      | cons d run =>
        obtain ⟨_, eq⟩ := pre
        obtain rfl : d = c := (List.cons.inj eq).1
        exact absurd (white d (by simp)) (free d (by simp))
    · exact ih (fun d hd => white d (by simp [hd])) run later free

private theorem shortRuns_token {token rest : List Nat} (stop : Break rest)
    (length : token.length ≤ Concrete.Lex.integerDigitLimit) (short : ShortRuns rest) :
    ShortRuns (token ++ rest) := by
  induction token with
  | nil => exact short
  | cons c token ih =>
    intro run infix_ free
    rcases List.infix_cons_iff.mp infix_ with ⟨tail, eq⟩ | later
    · refine Nat.le_trans (Nat.le_of_not_lt fun longer => ?_) length
      change run ++ tail = (c :: token) ++ rest at eq
      obtain ⟨more, same, split⟩ | ⟨more, same, split⟩ := List.append_eq_append_iff.mp eq
      · rw [same, List.length_append] at longer; omega
      · cases more with
        | nil => rw [same] at longer; simp at longer
        | cons d more => exact free d (by rw [same]; simp) (stop d _ split)
    · exact ih (by simp at length; omega) run later free

private theorem layout_short : ∀ (values : List StageInterface.TokenValue) (prev : Option String),
    (∀ v ∈ values, Reads v) → ShortRuns (scalars (layout prev (values.map spell)))
  | [], _, _ => by
    rw [List.map_nil, layout_nil]
    refine shortRuns_white (space := [10]) (rest := []) (by simp [whitespace_iff]) ?_
    intro run infix_ _
    rw [List.infix_nil.mp infix_]
    exact Nat.zero_le _
  | v :: values, prev, reads => by
    rw [List.map_cons, layout_cons]
    exact shortRuns_white (separator_facts prev _).1 (shortRuns_token (layout_break _ _)
      (reads v (by simp)).short (layout_short values _ fun w hw => reads w (by simp [hw])))

/-! ## The text reads back -/

/-- The slice-0 project holding `text` as `main.con`. -/
def source (text : String) : Source :=
  ⟨Project.singleton Core.mainSourcePath (Core.SourceText.ofBytes text.toUTF8.data.toList), ⟨0⟩, slice0⟩

private theorem digitRun_split {radix : Radix} {input digits rest : List Nat}
    (h : DigitRun radix input digits rest) :
    input = digits ++ rest ∧ ∀ c ∈ digits, ¬ Whitespace c := by
  induction h with
  | stop => exact ⟨rfl, by simp⟩
  | @cons c _ _ _ digit _ ih =>
    refine ⟨by rw [ih.1]; rfl, ?_⟩
    intro d hd
    rcases List.mem_cons.mp hd with rfl | hd
    · rintro (rfl | rfl | rfl | rfl) <;> revert digit <;> cases radix <;> decide
    · exact ih.2 d hd

/-- The registered lexer reads the text as exactly the program's tokens. -/
theorem text_lexes (h : A.Readable) {p : Program} (hp : A.ProgramIn p) :
    ∃ stream, Concrete.Lex.lexStream (source p.text) = .ok stream ∧
      stream.parserView.tokens.toList.map (·.value) = p.values := by
  have reads := program_reads h hp
  have shape : p.text = layout none (p.values.map spell) := by simp [Program.text, Program.spelled, Exhaustive.Program.text]
  have ascii := layout_ascii p.values none reads
  have short := layout_short p.values none reads
  obtain ⟨tokens, lexed, values⟩ := layout_stream ⟨0⟩ p.values none {} reads
  rw [← shape] at ascii short lexed
  have decodes := decodes_ascii fun c hc => (ascii c hc).2
  have found : (source p.text).project.fileAt (source p.text).entryFile =
      some (File.load Core.mainSourcePath (Core.SourceText.ofBytes p.text.toUTF8.data.toList)) := rfl
  have bytes : (File.load Core.mainSourcePath
      (Core.SourceText.ofBytes p.text.toUTF8.data.toList)).source.toBytes = p.text.toUTF8.data.toList :=
    Core.SourceText.toBytes_ofBytes _
  have lexes : Concrete.Driver.Refusals.LexesTo (source p.text) tokens := by
    refine ⟨_, found, _, ?_, ?_, lexed⟩
    · rw [bytes]; exact decodes
    · intro c hc
      have := ascii c hc
      omega
  rcases Concrete.Driver.Refusals.lexStream_of_lexesTo lexes with ⟨stream, ok, projected⟩ | ⟨limit, span, refused⟩
  · refine ⟨stream, ok, values_of_projection p ?_⟩
    have := congrArg (List.map Surface0.Token.value) projected
    rw [values] at this
    simpa [surfaceTokens_eq, toSurface0Token, Function.comp_def] using this
  · -- The scanner's digit limit needs a digit run longer than any token of the text.
    obtain ⟨rfl, file, found', exceeds⟩ := Concrete.Driver.Refusals.measured_of_lexStream refused
    rw [found] at found'
    cases found'
    obtain ⟨_, decodes', -, before, radix, input, digits, rest, split, -, run, long, -, -⟩ := exceeds
    rw [bytes] at decodes'
    cases decodes_unique decodes' decodes
    obtain ⟨rfl, free⟩ := digitRun_split run
    refine absurd (short digits ⟨before ++ radix.basePrefix, rest, ?_⟩ free) long
    rw [split]; simp

/-- **The printed text reads back.** The registered lexer and parser accept `p.text` and return a
tree that reads as `p` itself, grouping included. -/
theorem text_parses (h : A.Readable) {p : Program} (hp : A.ProgramIn p) :
    ∃ stream tree, Concrete.Lex.lexStream (source p.text) = .ok stream ∧
      ((sliceParser slice0).run stream.parserView).2 = some (.ok ⟨source p.text, .inl tree⟩) ∧
      readTree tree = some p := by
  obtain ⟨stream, lexed, values⟩ := text_lexes h hp
  obtain ⟨tree, steps, derives, read⟩ := derives_of_values p values
  have lexes := Concrete.Lex.Bridge.lexStream_lexes lexed
  have from_ : stream.parserView.source = source p.text := lexes.1
  refine ⟨stream, tree, lexed, ?_, read⟩
  have := (sliceParser_ok_derives_iff slice0 stream.parserView (.inl tree)).mpr
    ⟨lexes.2.1, steps, by rw [from_]; exact derives⟩
  rwa [from_] at this

/-- The printing is injective on the programs of a readable alphabet. -/
theorem text_injective (h : A.Readable) {p q : Program} (hp : A.ProgramIn p) (hq : A.ProgramIn q)
    (eq : p.text = q.text) : p = q := by
  obtain ⟨_, _, lp, pp, rp⟩ := text_parses h hp
  obtain ⟨_, _, lq, pq, rq⟩ := text_parses h hq
  rw [eq] at lp pp
  cases lp.symm.trans lq
  have := Option.some.inj (pp.symm.trans pq)
  cases this
  exact Option.some.inj (rp.symm.trans rq)

/-! ## The enumeration -/

/-- **The enumeration is the grammar up to the bound, over the alphabet's representatives.** For
every alphabet that repeats no entry name, local name or literal (`Alphabet.Distinct`) and is readable
(`Alphabet.Readable`: every name is an identifier, no reserved word and no longer than the scanner's
digit limit, and no literal's spelling, suffix included, is longer than that limit), and every `bound`:

* *sound*: the registered lexer and parser accept the text of every enumerated program as slice-0
  source of at most `bound` tokens, and the tree they return reads as that program;
* *complete*: every slice-0 source that they accept, whatever its layout and comments, reads as a
  program tree with exactly its token values; if it has at most `bound` tokens and its names and
  literals are in the alphabet (`Alphabet.ProgramIn`), that program is enumerated;
* *no duplicates*: neither a program nor a text occurs twice. -/
theorem enumeration_correct (distinct : A.Distinct) (readable : A.Readable) (bound : Nat) :
    (∀ p ∈ A.programs bound, ∃ stream tree,
      Concrete.Lex.lexStream (source p.text) = .ok stream ∧
      ((sliceParser slice0).run stream.parserView).2 = some (.ok ⟨source p.text, .inl tree⟩) ∧
      readTree tree = some p ∧ stream.parserView.tokens.size ≤ bound) ∧
    (∀ input : Source, ∀ stream tree, input.slice = slice0 →
      Concrete.Lex.lexStream input = .ok stream →
      ((sliceParser slice0).run stream.parserView).2 = some (.ok ⟨input, .inl tree⟩) →
      ∃ p : Program, readTree tree = some p ∧
        stream.parserView.tokens.toList.map (·.value) = p.values ∧
        (stream.parserView.tokens.size ≤ bound → A.ProgramIn p → p ∈ A.programs bound)) ∧
    (A.programs bound).Nodup ∧ ((A.programs bound).map Program.text).Nodup := by
  refine ⟨?_, ?_, distinct.programs bound, ?_⟩
  · intro p hp
    obtain ⟨hp, size⟩ := A.mem_programs.mp hp
    obtain ⟨stream, tree, lexed, parsed, read⟩ := text_parses readable hp
    obtain ⟨_, lexed', values⟩ := text_lexes readable hp
    cases lexed.symm.trans lexed'
    refine ⟨stream, tree, lexed, parsed, read, ?_⟩
    have := congrArg List.length values
    rw [List.length_map, Array.length_toList] at this
    rw [this]
    exact size
  · intro input stream tree slice lexed parsed
    have from_ : stream.parserView.source = input := (Concrete.Lex.Bridge.lexStream_lexes lexed).1
    have := (sliceParser_ok_derives_iff slice0 stream.parserView (.inl tree)).mp
      (by rw [from_]; exact parsed)
    obtain ⟨-, steps, derives⟩ := this
    rw [from_, slice] at derives
    obtain ⟨p, read, values⟩ := read_of_derives derives
    refine ⟨p, read, values, fun size names => A.mem_programs.mpr ⟨names, ?_⟩⟩
    have := congrArg List.length values
    rw [List.length_map, Array.length_toList] at this
    rw [this] at size
    exact size
  · refine List.pairwise_map.mpr ((distinct.programs bound).imp_of_mem ?_)
    intro p q hp hq ne eq
    exact ne (text_injective readable (A.mem_programs.mp hp).1 (A.mem_programs.mp hq).1 eq)

-- `enumeration_correct` rests on Lean's standard axioms alone (the axiom goldens cover no `ConcreteChecks` module).
/-- info: 'Exhaustive.Grammar.enumeration_correct' depends on axioms: [propext, Classical.choice, Quot.sound] -/
#guard_msgs in #print axioms enumeration_correct

theorem slice0Alphabet_distinct : slice0Alphabet.Distinct := ⟨by decide, by decide, by decide⟩

theorem slice0Alphabet_readable : slice0Alphabet.Readable := ⟨by decide, by decide, by decide⟩

/-! ## The cases the harness runs -/

-- By `rfl`, for the reason the definitions above are (ISS-0085).
private theorem cases_eq (bound : Nat) : (Space.grammar bound).cases =
    (((slice0Alphabet.programs bound).map Program.spelled).toArray.map (⟨.checked, ·⟩)) ++
      (((slice0Alphabet.programs bound).map Program.spelled).toArray.map (⟨.unchecked, ·⟩)) := rfl

/-- The harness's case array for the grammar space is the enumeration over `slice0Alphabet`, every
program on the checked route and then every program on the unchecked one, in the list's order. -/
theorem grammar_cases (bound : Nat) : (Space.grammar bound).cases.toList =
    (slice0Alphabet.programs bound).map (fun p => ⟨.checked, p.spelled⟩) ++
      (slice0Alphabet.programs bound).map (fun p => ⟨.unchecked, p.spelled⟩) := by
  simp [cases_eq, Function.comp_def]

/-- On each route, the texts of the harness's cases are the texts of the enumeration that
`enumeration_correct` describes, and none occurs twice. -/
theorem grammar_cases_correct (bound : Nat) (route : Route) :
    (((Space.grammar bound).cases.toList.filter (·.route == route)).map (·.program.text)) =
      (slice0Alphabet.programs bound).map Program.text ∧
    ((slice0Alphabet.programs bound).map Program.text).Nodup := by
  refine ⟨?_, (enumeration_correct slice0Alphabet_distinct slice0Alphabet_readable bound).2.2.2⟩
  have kept (r : Route) : ((slice0Alphabet.programs bound).map fun p => (⟨r, p.spelled⟩ : Case)).filter
      (·.route == route) = if r == route then (slice0Alphabet.programs bound).map fun p => ⟨r, p.spelled⟩ else [] := by
    rw [List.filter_map]
    change (List.filter (fun _ => r == route) _).map _ = _
    cases r == route
    · simp
    · exact congrArg _ (List.filter_eq_self.mpr fun _ _ => rfl)
  rw [grammar_cases, List.filter_append, kept, kept]
  have text : (slice0Alphabet.programs bound).map Program.text =
      (slice0Alphabet.programs bound).map fun p => p.spelled.text := rfl
  rw [text]
  cases route
  · rw [ite_eq_left (by decide), ite_eq_right (by decide)]
    simp [Function.comp_def]
  · rw [ite_eq_right (by decide), ite_eq_left (by decide)]
    simp [Function.comp_def]

end Exhaustive.Grammar
