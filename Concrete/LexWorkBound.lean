import Concrete.LexWork

/-!
# The registered lexer's charge is linear in the source's bytes

`lexStreamWork_cost`: the charge `Lex.lexStreamWork` attaches to the production scan is at most
`658 * n + 1` for a file of `n` bytes, whether the scan accepts or refuses. A token costs a
multiple of its own length (`nextTokenWork_cost`): that is what the string arm before ISS-0200 broke,
and `rescanSpell_cost_ge` states its charge on one empty literal from below, by what is left of the
file.

The roots the compiler runs for `lexStream`, `lexLossless` and `lex` are built here, after the bounds:
each runs a `BoundedWork` that holds the charged scan and its bound (`lexStreamBounded`,
`lexLosslessBounded`), so the bound is a field of what runs and not a theorem beside it.
-/

namespace Concrete.Lex
open ConcreteSpec ConcreteSpec.Surface0

/-! ## Decoding -/

theorem decodes_length {bytes : List UInt8} {cs : List Nat} (h : Utf8.Decodes bytes cs) :
    cs.length ≤ bytes.length := by
  induction h with
  | nil => exact Nat.le_refl _
  | cons enc _ ih =>
    have := List.length_pos_iff.mpr (encodes_nonempty enc)
    simp only [List.length_cons, List.length_append]
    omega

/-! ## Token classes -/

theorem scanIdentBody_length (cs : List Nat) :
    (scanIdentBody cs).1.length + (scanIdentBody cs).2.length = cs.length := by
  induction cs with
  | nil => rfl
  | cons c cs ih =>
    simp only [scanIdentBody]
    split
    · simp only [List.length_cons]; omega
    · simp

theorem identifierWork_cost (cs : List Nat) :
    (identifierWork cs).cost ≤ ((identifier cs).map fun out => out.1.length).getD 0 * 2 + 1 := by
  cases cs with
  | nil => exact Nat.zero_le _
  | cons c cs =>
    have scan := scanIdentBodyWork_cost cs
    simp only [identifierWork, identifier, work_bind_cost, WorkM.charge_cost]
    split
    · simp only [work_bind_cost, work_pure_cost, Option.map_some, Option.getD_some, List.length_cons]; omega
    · simp [work_pure_cost]

/-- What looking a word up in the whole word table can cost. -/
theorem wordValueWork_cost (name : String) : (wordValueWork name).cost ≤ 558 := by
  have entries : 9 * wordTokens.length = 558 := by decide
  exact Nat.le_trans (lookupWork_cost name wordTokens) (Nat.le_of_eq entries)

theorem boundedDigits_length {radix : Radix} {budget : Nat} {input : List Nat} {out : List Nat × List Nat}
    (h : boundedDigits radix budget input = some out) : input.length = out.1.length + out.2.length := by
  induction input generalizing budget out with
  | nil => cases budget <;> (cases h; rfl)
  | cons c cs ih =>
    by_cases digit : BaseDigit radix c
    · cases budget with
      | zero => simp [boundedDigits, digit] at h
      | succ budget =>
        simp only [boundedDigits, digit, ↓reduceIte, Option.map_eq_some_iff] at h
        obtain ⟨⟨digits, rest⟩, found, rfl⟩ := h
        have := ih found
        simp only [List.length_cons] at *
        omega
    · cases budget <;> (simp only [boundedDigits, digit, ↓reduceIte] at h; cases h; simp)

theorem longestMatchAux_width {widest : Nat} (input : List Nat) (table : List (List Nat))
    (bounded : ∀ token ∈ table, token.length ≤ widest) :
    ((longestMatchAux input table).map fun out => out.1.length).getD 0 ≤ widest := by
  induction table with
  | nil => exact Nat.zero_le _
  | cons token table ih =>
    have rest := ih fun other member => bounded other (List.mem_cons_of_mem _ member)
    have head := bounded token List.mem_cons_self
    simp only [longestMatchAux]
    split
    · exact rest
    · split
      · exact rest
      · split
        · exact head
        · rename_i found
          rw [found] at rest
          split
          · exact head
          · exact rest

theorem punctuationTokenWork_cost (input : List Nat) : (punctuationTokenWork input).cost ≤ 247 := by
  have widths : ∀ token ∈ punctuationScalars, token.length ≤ 2 := by decide
  have entries : punctuationScalars.length = 13 := by decide
  have count : punctuation.length = 13 := by decide
  have scan := longestMatchAuxWork_cost input punctuationScalars widths
  have width := longestMatchAux_width input punctuationScalars widths
  rw [entries] at scan
  simp only [punctuationTokenWork, work_bind_cost, longestMatchAuxWork_result]
  split
  · simp only [work_pure_cost]; omega
  · rename_i lexeme rest found
    rw [found] at width
    simp only [Option.map_some, Option.getD_some] at width
    have text := scalarTextWork_cost lexeme
    have looked := lookupWork_cost (scalarTextWork lexeme).result punctuation
    simp only [work_bind_cost, work_pure_cost, WorkM.attach]
    omega

/-- A string decodes to no more scalars than its scan consumed. -/
theorem stringBody_decoded {cs taken decoded rest : List Nat}
    (h : stringBody cs = .ok (taken, decoded, rest)) : decoded.length ≤ taken.length := by
  induction cs using stringBody.induct generalizing taken decoded rest with
  | case1 | case5 => cases h
  | case2 => cases h; exact Nat.zero_le _
  | case3 escaped input d found ih =>
    simp only [stringBody, found] at h
    obtain ⟨_, _, _, scanned, same⟩ := stringPrepend_ok h
    cases same
    have := ih scanned
    simp only [List.length_cons, List.length_append, List.length_nil]
    omega
  | case4 escaped input absent => simp [stringBody, absent] at h
  | case6 c input _ _ _ raw => cases input <;> simp [stringBody, raw] at h
  | case7 c input _ _ _ raw ih =>
    have unfolded : stringBody (c :: input) = stringPrepend [c] c (stringBody input) := by
      cases input <;> simp [stringBody, raw]
    obtain ⟨_, _, _, scanned, same⟩ := stringPrepend_ok (unfolded ▸ h)
    cases same
    have := ih scanned
    simp only [List.length_cons, List.length_append, List.length_nil]
    omega

theorem labelWork_cost (cs : List Nat) :
    (labelWork cs).cost ≤ ((label cs).map fun out => out.1.length).getD 0 * 2 + 2 := by
  unfold labelWork
  split
  · rename_i input
    have scan := identifierWork_cost input
    simp only [work_bind_cost, WorkM.charge_cost, identifierWork_result, label]
    cases found : identifier input with
    | none => simp only [found, Option.map_none, Option.getD_none, work_pure_cost] at *; omega
    | some out =>
      simp only [found, Option.map_some, Option.getD_some, work_pure_cost, List.length_cons] at *; omega
  · exact Nat.zero_le _

/-! ## Refusals -/

theorem literalFailureWork_cost (fileId : ConcreteSpec.Core.FileId) (pos : Position) (input : List Nat)
    (offset width : Nat) (issue : ConcreteSpec.StageInterface.LexIssue) :
    (literalFailureWork fileId pos input offset width issue).cost ≤ 2 * input.length := by
  simp only [literalFailureWork, work_bind_cost, work_pure_cost, foldTakeWork_cost, foldTakeWork_result,
    List.length_drop]
  omega

theorem byteFailureWork_cost (fileId : ConcreteSpec.Core.FileId) (pos : Position) (input : List Nat)
    (reason : ByteError) : (byteFailureWork fileId pos input reason).cost ≤ 2 * input.length :=
  literalFailureWork_cost ..

/-- The scalars an integer refusal cites beyond its digits. -/
def suffixScalars : IntegerError → Nat
  | .invalidSuffix suffix => suffix.length
  | _ => 0

theorem integerFailureWork_cost (fileId : ConcreteSpec.Core.FileId) (pos : Position) (input : List Nat)
    (radix : Radix) (digits : List Nat) (reason : IntegerError) :
    (integerFailureWork fileId pos input radix digits reason).cost ≤
      2 * input.length + digits.length + suffixScalars reason := by
  have render := literalFailureWork_cost fileId pos input
  cases reason with
  | missingDigits | leadingZero =>
    simp only [integerFailureWork, work_bind_cost, work_pure_cost]
    refine Nat.le_trans (Nat.add_le_add_left (render _ _ _) _) ?_
    omega
  | invalidSuffix suffix =>
    simp only [integerFailureWork, work_bind_cost, work_pure_cost, lengthWork_cost, suffixScalars]
    refine Nat.le_trans (Nat.add_le_add_left (render _ _ _) _) ?_
    omega

theorem digitRunFailureWork_cost (fileId : ConcreteSpec.Core.FileId) (pos : Position) (input : List Nat)
    (radix : Radix) (digitInput : List Nat) (limit : Nat) :
    (digitRunFailureWork fileId pos input radix digitInput limit).cost ≤ 2 * input.length + 4 := by
  simp only [digitRunFailureWork, work_bind_cost, WorkM.charge_cost]
  split
  · have := integerFailureWork_cost fileId pos input radix [] .leadingZero
    simp only [List.length_nil, suffixScalars] at this
    omega
  · have := literalFailureWork_cost fileId pos input (radix.basePrefix.length + limit) 1 (.digitLimit limit)
    omega

theorem unrecognizedTokenWork_cost (fileId : ConcreteSpec.Core.FileId) (pos : Position) (input : List Nat) :
    (unrecognizedTokenWork fileId pos input).cost ≤ 2 * input.length + 2 := by
  unfold unrecognizedTokenWork
  split
  · simp only [work_bind_cost, WorkM.charge_cost]
    split
    · rw [Nat.add_comm]
      exact Nat.add_le_add_right (literalFailureWork_cost ..) 2
    · rw [Nat.add_comm]
      exact Nat.add_le_add_right (byteFailureWork_cost ..) 2
  · exact Nat.le_trans (literalFailureWork_cost ..) (Nat.le_add_right _ _)
  · exact Nat.le_add_left _ _

/-! ## Tokens -/

theorem finishIntegerDigitsWork_cost (radix : Radix) (digitOut : List Nat × List Nat) :
    (finishIntegerDigitsWork radix digitOut).cost ≤
      2 * (scanIdentBody digitOut.2).1.length + 3 * digitOut.1.length + 43 := by
  obtain ⟨digits, rest⟩ := digitOut
  have scan := scanIdentBodyWork_cost rest
  simp only [finishIntegerDigitsWork, work_bind_cost, scanIdentBodyWork_result]
  cases digits with
  | nil => simp only [work_pure_cost, List.length_nil]; omega
  | cons c cs =>
    simp only [work_bind_cost, WorkM.charge_cost]
    split
    · have base : radix.basePrefix.length ≤ 2 := by cases radix <;> decide
      simp only [work_bind_cost, decodeSuffixWork, work_bind_result, work_pure_result, work_pure_cost,
        WorkM.charge_cost]
      split
      · simp only [work_bind_cost, work_pure_cost, positionalValueWork, foldlWork_cost, appendWork_cost,
          appendWork_result]
        omega
      · simp only [work_pure_cost]; omega
    · simp only [work_pure_cost]; omega

theorem finishIntegerDigits_lexeme {radix : Radix} {digitOut : List Nat × List Nat} {token : IntegerToken}
    (h : finishIntegerDigits radix digitOut = .ok (some token)) :
    token.lexeme.length =
      radix.basePrefix.length + digitOut.1.length + (scanIdentBody digitOut.2).1.length := by
  obtain ⟨digits, rest⟩ := digitOut
  unfold finishIntegerDigits at h
  dsimp only at h
  split at h
  · split at h <;> cases h
  · split at h
    · split at h
      · cases h
        simp only [List.length_append]
      · cases h
    · cases h

theorem finishIntegerDigits_error {radix : Radix} {digitOut : List Nat × List Nat} {suffix : List Nat}
    (h : finishIntegerDigits radix digitOut = .error (.invalidSuffix suffix)) :
    suffix = (scanIdentBody digitOut.2).1 := by
  obtain ⟨digits, rest⟩ := digitOut
  unfold finishIntegerDigits at h
  dsimp only at h
  split at h
  · split at h <;> cases h
  · split at h
    · split at h <;> cases h
      rfl
    · cases h

/-- Text that starts neither a word nor a number: the integer trial reads one scalar. -/
theorem no_integer {input : List Nat} {digitOut : List Nat × List Nat} (noWord : identifier input = none)
    (bounded : boundedDigits (splitRadix input).1 integerDigitLimit (splitRadix input).2 = some digitOut)
    (none' : finishIntegerDigits (splitRadix input).1 digitOut = .ok none) :
    digitOut.1 = [] ∧ (scanIdentBody digitOut.2).1 = [] := by
  have scanned := boundedDigits_eq bounded
  have run := scanDigits_sound (splitRadix input).1 (splitRadix input).2
  rw [scanned] at run
  obtain ⟨digits, rest⟩ := digitOut
  unfold finishIntegerDigits at none'
  dsimp only at none' run ⊢
  split at none'
  · split at none'
    · rename_i decimal
      have whole := splitRadix_spec input
      rw [decimal] at whole run
      change input = (splitRadix input).2 at whole
      rw [← whole] at run
      refine ⟨rfl, ?_⟩
      cases run with
      | stop _ noDigit =>
        cases input with
        | nil => rfl
        | cons c cs =>
          have notStart : ¬ IdentStart c := by
            intro start
            simp [identifier, start] at noWord
          have notContinue : ¬ IdentContinue c := fun is => is.elim notStart (noDigit c cs rfl)
          simp [scanIdentBody, notContinue]
    · cases none'
  · split at none'
    · split at none' <;> cases none'
    · cases none'

/-- What the number scanner may cost: five units for each scalar of the number, and for a refusal
eight for each scalar of the input. -/
def numberUnits (input : List Nat) : Except Refusal (Option IntegerToken) → Nat
  | .ok (some token) => 5 * token.lexeme.length + 48
  | .ok none => 48
  | .error _ => 8 * input.length + 48

theorem numberWork_cost (fileId : ConcreteSpec.Core.FileId) {input : List Nat} (pos : Position)
    (noWord : identifier input = none) :
    (numberWork fileId input pos).cost ≤ numberUnits input (numberWork fileId input pos).result := by
  have digitsRead := boundedDigitsWork_cost (splitRadix input).1 integerDigitLimit (splitRadix input).2
  have whole := congrArg List.length (splitRadix_spec input)
  simp only [List.length_append] at whole
  simp only [numberWork, work_bind_cost, work_bind_result, boundedDigitsWork_result, WorkM.charge_cost]
  cases bounded : boundedDigits (splitRadix input).1 integerDigitLimit (splitRadix input).2 with
  | none =>
    rw [bounded] at digitsRead
    have render := digitRunFailureWork_cost fileId pos input (splitRadix input).1 (splitRadix input).2
      integerDigitLimit
    simp only [work_bind_cost, work_bind_result, work_pure_cost, work_pure_result, numberUnits, digitUnits] at *
    omega
  | some digits =>
    rw [bounded] at digitsRead
    simp only [digitUnits] at digitsRead
    have finish := finishIntegerDigitsWork_cost (splitRadix input).1 digits
    have parts := boundedDigits_length bounded
    have suffixPart := scanIdentBody_length digits.2
    simp only [work_bind_cost, work_bind_result, finishIntegerDigitsWork_result] at *
    cases found : finishIntegerDigits (splitRadix input).1 digits with
    | error reason =>
      have render := integerFailureWork_cost fileId pos input (splitRadix input).1 digits.1 reason
      have cited : suffixScalars reason ≤ (scanIdentBody digits.2).1.length := by
        cases reason with
        | invalidSuffix suffix =>
          exact Nat.le_of_eq (congrArg List.length (finishIntegerDigits_error found))
        | _ => exact Nat.zero_le _
      simp only [work_bind_cost, work_bind_result, work_pure_cost, work_pure_result, numberUnits]
      omega
    | ok out =>
      cases out with
      | some token =>
        have lexeme := finishIntegerDigits_lexeme found
        simp only [work_pure_cost, work_pure_result, numberUnits]
        omega
      | none =>
        obtain ⟨noDigits, noSuffix⟩ := no_integer noWord bounded found
        rw [noDigits, noSuffix] at finish
        rw [noDigits] at digitsRead
        simp only [List.length_nil, work_pure_cost, work_pure_result, numberUnits] at *
        omega

/-- The scalars a token's charge is measured against: its own, or for a refusal the input's. -/
def tokenScalars (input : List Nat) : Except Refusal (LosslessValue × List Nat × List Nat) → Nat
  | .ok token => token.2.1.length
  | .error _ => input.length

/-- **A token costs a multiple of its own length**, and a refusal a multiple of what is left. -/
theorem nextTokenWork_cost (fileId : ConcreteSpec.Core.FileId) (input : List Nat) (pos : Position) :
    (nextTokenWork consumedSpell fileId input pos).cost ≤
      16 * tokenScalars input (nextToken fileId input pos) + 600 := by
  rw [← nextTokenWork_result consumedSpell_exact]
  unfold nextTokenWork
  have word := identifierWork_cost input
  simp only [work_bind_cost, work_bind_result, identifierWork_result]
  cases noWord : identifier input with
  | some pair =>
    rw [noWord] at word
    simp only [Option.map_some, Option.getD_some] at word
    have text := scalarTextWork_cost pair.1
    have value := wordValueWork_cost (scalarText pair.1)
    simp only [work_bind_cost, work_bind_result, work_pure_cost, work_pure_result, scalarTextWork_result,
      tokenScalars]
    omega
  | none =>
    rw [noWord] at word
    simp only [Option.map_none, Option.getD_none] at word
    have tried := Nat.le_trans (leadingNumberWork_cost fileId input pos) (numberWork_cost fileId pos noWord)
    simp only [work_bind_cost, work_bind_result, leadingNumberWork_result, WorkM.charge_cost]
    cases number : (numberWork fileId input pos).result with
    | error refusal =>
      rw [number] at tried
      simp only [work_pure_cost, work_pure_result, tokenScalars, numberUnits] at *
      omega
    | ok out =>
      rw [number] at tried
      cases out with
      | some token =>
        simp only [work_pure_cost, work_pure_result, tokenScalars, numberUnits] at *
        omega
      | none =>
        simp only [numberUnits] at tried
        have punct := punctuationTokenWork_cost input
        simp only [work_bind_cost, work_bind_result, punctuationTokenWork_result]
        cases punctuationToken input with
        | some triple => simp only [work_pure_cost, work_pure_result, tokenScalars]; omega
        | none =>
          simp only
          split
          · rename_i cs
            have body := stringBodyWork_cost cs
            simp only [work_bind_cost, work_bind_result, stringBodyWork_result]
            cases scanned : stringBody cs with
            | ok triple =>
              obtain ⟨taken, decoded, rest⟩ := triple
              rw [scanned] at body
              have text := scalarTextWork_cost decoded
              have short := stringBody_decoded scanned
              simp only [work_bind_cost, work_bind_result, work_pure_cost, work_pure_result, tokenScalars,
                stringScanUnits, consumedSpell, WorkM.charge_cost, List.length_cons] at *
              omega
            | error reason =>
              rw [scanned] at body
              have render := literalFailureWork_cost fileId pos (34 :: cs) (1 + reason.2) 1 (.string reason.1)
              simp only [work_bind_cost, work_bind_result, work_pure_cost, work_pure_result, tokenScalars,
                stringScanUnits, List.length_cons] at *
              omega
          · simp only [work_bind_cost, work_bind_result, byteLiteralWork, work_pure_result, work_pure_cost,
              WorkM.charge_cost]
            cases byteLiteral input with
            | error reason =>
              have render := byteFailureWork_cost fileId pos input reason
              simp only [work_bind_cost, work_bind_result, work_pure_cost, work_pure_result, tokenScalars]
              omega
            | ok out =>
              cases out with
              | some triple => simp only [work_pure_cost, work_pure_result, tokenScalars]; omega
              | none =>
                have quoted := labelWork_cost input
                simp only [work_bind_cost, work_bind_result, labelWork_result]
                cases labeled : label input with
                | some pair =>
                  rw [labeled] at quoted
                  have text := scalarTextWork_cost pair.1.tail
                  simp only [List.length_tail] at text
                  simp only [Option.map_some, Option.getD_some] at quoted
                  simp only [work_bind_cost, work_bind_result, work_pure_cost, work_pure_result, tokenScalars]
                  omega
                | none =>
                  rw [labeled] at quoted
                  simp only [Option.map_none, Option.getD_none] at quoted
                  have render := unrecognizedTokenWork_cost fileId pos input
                  simp only [work_bind_cost, work_bind_result, work_pure_cost, work_pure_result, tokenScalars]
                  omega

theorem tokensLoop_cost (fileId : ConcreteSpec.Core.FileId) (fuel : Nat) (input : List Nat) (pos : Position)
    (comment : Bool) (acc : List Piece) :
    (tokensLoop consumedSpell fileId fuel input pos comment acc).cost ≤ 622 * input.length + acc.length := by
  induction fuel generalizing input pos comment acc with
  | zero =>
    rw [tokensLoop_eq, WorkLoop.run_eq]
    cases input <;> simp [tokensStep, work_bind_cost, work_bind_result, work_pure_cost, work_pure_result]
  | succ fuel ih =>
    have recorded (stop : Position) : (recordSpace fileId pos stop acc).length ≤ acc.length + 1 := by
      unfold recordSpace; split <;> simp
    have extended (stop : Position) : (extendComment fileId pos stop acc).length ≤ acc.length + 1 := by
      unfold extendComment; split <;> simp
    simp only [tokensLoop_eq] at *
    rw [WorkLoop.run_eq]
    cases input with
    | nil => simp [tokensStep, work_bind_cost, work_bind_result, work_pure_cost, work_pure_result]
    | cons c cs =>
      simp only [tokensStep, work_bind_cost, work_bind_result, WorkM.charge_cost]
      have size : (c :: cs).length = cs.length + 1 := rfl
      split
      · split
        · have next := ih cs (pos.advance c) true (extendComment fileId pos (pos.advance c) acc)
          have := extended (pos.advance c)
          simp only [work_pure_cost, work_pure_result, Sum.elim_inr]
          omega
        · simp only [work_pure_cost, work_pure_result, Sum.elim_inl]; omega
      · split
        · have next := ih cs (pos.advance c) false (recordSpace fileId pos (pos.advance c) acc)
          have := recorded (pos.advance c)
          simp only [work_pure_cost, work_pure_result, Sum.elim_inr]
          omega
        · split
          · rename_i rest same
            cases same
            simp only [work_pure_cost, work_pure_result, Sum.elim_inr]
            refine Nat.le_trans (Nat.add_le_add_left (ih ..) _) ?_
            simp only [List.length_cons]
            omega
          · have token := nextTokenWork_cost fileId (c :: cs) pos
            simp only [work_bind_cost, work_bind_result, nextTokenWork_result consumedSpell_exact]
            cases scanned : nextToken fileId (c :: cs) pos with
            | error =>
              rw [scanned] at token
              simp only [work_pure_cost, work_pure_result, Sum.elim_inl, tokenScalars] at *
              omega
            | ok triple =>
              obtain ⟨value, lexeme, rest⟩ := triple
              rw [scanned] at token
              obtain ⟨split, some'⟩ := token_split (nextToken_sound scanned)
              have split := congrArg List.length split
              have some' := List.length_pos_iff.mpr some'
              simp only [work_bind_cost, work_bind_result, work_pure_cost, work_pure_result, Sum.elim_inr]
              refine Nat.le_trans (Nat.add_le_add_left (ih ..) _) ?_
              simp only [foldlWork_cost, tokenScalars, List.length_append, List.length_cons] at *
              omega

theorem encodingFailureWork_cost (bytes : List UInt8) (fileId : ConcreteSpec.Core.FileId) (error : DecodeError) :
    (encodingFailureWork bytes fileId error).cost ≤ 2 * bytes.length := by
  simp only [encodingFailureWork, work_bind_cost, work_pure_cost, foldTakeWork_cost, foldTakeWork_result,
    List.length_drop]
  omega

theorem lexLosslessWork_cost (src : ByteArray) (bytes : List UInt8) (listed : src.data.toList = bytes)
    (fileId : ConcreteSpec.Core.FileId) :
    (lexLosslessWork consumedSpell consumedSpell_exact src bytes listed fileId).cost ≤ 637 * bytes.length := by
  have decode := checkSourceWork_cost bytes
  simp only [lexLosslessWork, work_bind_cost, WorkM.attach]
  split
  · rename_i e _ _
    have render := encodingFailureWork_cost bytes fileId e
    simp only [work_bind_cost, work_pure_cost]
    omega
  · rename_i cs found decoded
    have short : cs.length ≤ bytes.length :=
      decodes_length (checkSource_sound ((checkSourceWork_result bytes).symm.trans found)).1
    have scan := tokensLoop_cost fileId (lengthWork cs).result cs {} false []
    simp only [List.length_nil] at scan
    simp only [work_bind_cost, lengthWork_cost]
    split <;> simp only [work_pure_cost] <;> omega

/-! ## The retained stream -/

theorem scalarText_bytes (cs : List Nat) : (scalarText cs).utf8ByteSize ≤ 4 * cs.length := by
  have chars (xs : List Char) : (String.ofList xs).utf8ByteSize ≤ 4 * xs.length := by
    induction xs with
    | nil => exact Nat.zero_le _
    | cons c xs ih =>
      have := c.utf8Size_le_four
      rw [show String.ofList (c :: xs) = String.singleton c ++ String.ofList xs by
        simp [String.ofList_cons]]
      simp only [String.utf8ByteSize_append, String.utf8ByteSize_singleton, List.length_cons]
      omega
  simpa [scalarText] using chars (cs.map Char.ofNat)

theorem stringBody_judged_decoded {cs : List Nat} {out : List Nat × List Nat} (h : StringBody cs out) :
    out.1.length + out.2.length ≤ cs.length := by
  induction h with
  | close => simp
  | raw _ _ ih | escape _ _ ih => simp only [List.length_cons] at *; omega

/-- The pieces of a stream are no more than its bytes, and their copies move no more than thirteen bytes
for each byte of the source. -/
theorem PieceStream.copies {fileId : ConcreteSpec.Core.FileId} {pos : Position} {bytes : List UInt8}
    {scalars : List Nat} {pieces : List Piece} (h : PieceStream fileId pos bytes scalars pieces) :
    pieces.length ≤ bytes.length ∧ (pieces.map Bridge.pieceBytes).sum ≤ 13 * bytes.length := by
  induction h with
  | nil => exact ⟨Nat.le_refl _, Nat.zero_le _⟩
  | @cons pos chunk bytes spelling suffix piece rest decoded meaning _ ih =>
    have width : piece.span.stop - piece.span.start = chunk.length := by
      rw [meaning.span_eq]
      simp only [Position.span, decoded_width decoded]
      omega
    have short := decodes_length decoded
    have some' := List.length_pos_iff.mpr meaning.spelling_nonempty
    have copied : Bridge.pieceBytes piece ≤ 13 * chunk.length := by
      cases meaning with
      | whitespace | comment => simp only [Bridge.pieceBytes, width]; omega
      | @token _ _ value _ _ payload =>
        cases value with
        | stringLiteral text =>
          obtain ⟨body, decoded, same, judged, rfl⟩ := payload
          have inside := stringBody_judged_decoded judged
          have text := scalarText_bytes decoded
          have whole := congrArg List.length same
          simp only [List.length_append, List.length_cons] at whole inside
          simp only [Piece.span] at width
          simp only [Bridge.pieceBytes]
          omega
        | parsed | byteLiteral | label => simp only [Bridge.pieceBytes, width]; omega
    simp only [List.length_cons, List.length_append, List.map_cons, List.sum_cons]
    omega

namespace Bridge
open ConcreteSpec.StageInterface (Source RetainedToken RawPiece)

/-- Grouping neither adds nor drops a piece. -/
theorem group_count (pieces : List RetainedPiece) :
    (group pieces).entries.length + ((group pieces).entries.map fun entry => entry.1.length).sum +
      (group pieces).trailing.length = pieces.length := by
  induction pieces with
  | nil => rfl
  | cons piece rest ih =>
    rw [show group (piece :: rest) = (group rest).prepend piece from rfl]
    generalize group rest = runs at ih
    obtain ⟨entries, trailing⟩ := runs
    cases piece with
    | inr => simp only [Runs.prepend, List.length_cons, List.map_cons, List.sum_cons, List.length_nil] at *; omega
    | inl =>
      cases entries <;>
        simp only [Runs.prepend, List.length_cons, List.map_cons, List.sum_cons, List.length_nil, List.map_nil,
          List.sum_nil] at * <;> omega

theorem retainWork_cost (source : Source) (stream : LosslessStream) :
    (retainWork source stream).cost ≤ 17 * stream.source.data.toList.length := by
  obtain ⟨_, meaning⟩ := stream.meaning
  obtain ⟨few, copies⟩ := meaning.copies
  have count := group_count (stream.pieces.attach.map (retainPiece stream))
  simp only [List.length_map, List.length_attach] at count
  rw [retainWork_cost_eq, Runs.streamWork_cost]
  omega

end Bridge

/-! ## The registered lexer -/

/-- The bytes of the file a source's run starts from; none when the project has no such file. -/
def entryBytes (source : ConcreteSpec.StageInterface.Source) : Nat :=
  ((source.project.fileAt source.entryFile).map fun file => file.source.bytes.length).getD 0

/-- **The registered lexer's charge is linear in the bytes of the file it scans**, whether it accepts
or refuses. -/
theorem lexStreamWork_cost (source : ConcreteSpec.StageInterface.Source) :
    (lexStreamWork source).cost ≤ 658 * entryBytes source + 1 := by
  simp only [lexStreamWork, lexStreamWith, entryBytes, work_bind_cost, WorkM.charge_cost]
  cases source.project.fileAt source.entryFile with
  | none => exact Nat.le_add_left _ _
  | some file =>
    have listed : (byteArrayWork (mapWork UInt8.ofNat file.source.bytes).result).result.data.toList =
        (mapWork UInt8.ofNat file.source.bytes).result := by rw [byteArrayWork_result]
    have scan := lexLosslessWork_cost _ _ listed source.entryFile
    simp only [mapWork_result, List.length_map] at scan
    simp only [work_bind_cost, mapWork_cost, byteArrayWork_cost, mapWork_result, List.length_map, WorkM.attach,
      lexFileWork, Option.map_some, Option.getD_some]
    split
    · rename_i stream found _
      have scanned := (lexLosslessWork_result ..).symm.trans found
      have kept := Bridge.retainWork_cost source stream
      rw [(lexLossless_origin scanned).1, byteArrayWork_result] at kept
      simp only [List.length_map] at kept
      simp only [work_bind_cost, work_pure_cost]
      omega
    · simp only [work_pure_cost]
      omega

/-! ## The arm ISS-0200 removed

With `rescanSpell` in place of `consumedSpell` and nothing else changed, the scan gives the same
tokens (`lexStreamWith_result`) and its charge on `k` empty literals grows with `k * k`
(`rescan_quadratic`), so no linear bound holds (`rescan_unbounded`): in particular the registered
lexer with that arm exceeds the bound `lexStreamBounded` carries on some one-file project
(`rescan_not_bounded`). -/

/-- One string literal under the old arm pays for everything left of the file, twice. -/
theorem rescanSpell_cost_ge (cs taken rest : List Nat) (split : cs = taken ++ rest) :
    2 * rest.length ≤ (rescanSpell (34 :: cs) taken rest).cost := by
  subst split
  simp only [rescanSpell, work_bind_cost, lengthWork_cost, List.length_cons, List.length_append]
  omega

/-- The charge of a literal includes the charge of finding its spelling. -/
theorem nextTokenWork_spelling_cost (spell : StringSpelling) (fileId : ConcreteSpec.Core.FileId)
    (pos : Position) {cs taken decoded rest : List Nat} (scanned : stringBody cs = .ok (taken, decoded, rest)) :
    (spell (34 :: cs) taken rest).cost ≤ (nextTokenWork spell fileId (34 :: cs) pos).cost := by
  have noPunct : punctuationToken (34 :: cs) = none := by
    have := punct_of_head (cs := cs) quote_not_punct.1
    simpa only [punct, Option.map_eq_none_iff] using this
  have noNumber : (leadingNumberWork fileId (34 :: cs) pos).result = .ok none := rfl
  unfold nextTokenWork
  simp only [work_bind_cost, identifierWork_result, identifier_of_not_start
    (show ¬ IdentStart 34 by decide), noNumber, punctuationTokenWork_result, noPunct, stringBodyWork_result,
    scanned]
  omega

/-- `k` empty string literals, then a character no token starts with. -/
def emptyStrings : Nat → List Nat
  | 0 => [64]
  | k + 1 => 34 :: 34 :: emptyStrings k

theorem emptyStrings_length (k : Nat) : (emptyStrings k).length = 2 * k + 1 := by
  induction k with
  | zero => rfl
  | succ k ih => simp only [emptyStrings, List.length_cons, ih]; omega

theorem rescan_quadratic (fileId : ConcreteSpec.Core.FileId) (k fuel : Nat) (pos : Position)
    (acc : List Piece) (enough : k < fuel) :
    2 * (k * k) ≤ (tokensLoop rescanSpell fileId fuel (emptyStrings k) pos false acc).cost := by
  induction k generalizing fuel pos acc with
  | zero => exact Nat.zero_le _
  | succ k ih =>
    cases fuel with
    | zero => omega
    | succ fuel =>
      have scanned : stringBody (34 :: emptyStrings k) = .ok ([34], [], emptyStrings k) := rfl
      have rescanned := rescanSpell_cost_ge (34 :: emptyStrings k) [34] (emptyStrings k) rfl
      have token := nextTokenWork_spelling_cost rescanSpell fileId pos scanned
      have found : (nextTokenWork rescanSpell fileId (34 :: 34 :: emptyStrings k) pos).result =
          .ok (.stringLiteral (scalarText []), [34, 34], emptyStrings k) := by
        rw [nextTokenWork_result rescanSpell_exact]
        have noPunct := punct_of_head (cs := 34 :: emptyStrings k) quote_not_punct.1
        unfold nextToken
        simp only [identifier_of_not_start (show ¬ IdentStart 34 by decide),
          splitRadix_of_not_zero (show (34 : Nat) ≠ 48 by decide),
          boundedDigits_of_not_digit (show ¬ BaseDigit .decimal 34 by decide), finishIntegerDigits_nil,
          noPunct, scanned]
        rfl
      have length := emptyStrings_length k
      have notSpace : whitespace? 34 = false := by decide
      have later := ih fuel (Position.advance (Position.advance pos 34) 34) (.token (.stringLiteral (scalarText []))
        (pos.span (Position.advance (Position.advance pos 34) 34) fileId) :: acc) (by omega)
      simp only [tokensLoop_eq] at *
      rw [WorkLoop.run_eq]
      simp only [emptyStrings, tokensStep, Bool.false_and, Bool.false_eq_true, ↓reduceIte, notSpace,
        work_bind_cost, work_bind_result, WorkM.charge_cost, found, work_pure_cost, work_pure_result,
        Sum.elim_inr, foldlWork_result, foldlWork_cost]
      have square : 2 * ((k + 1) * (k + 1)) = 2 * (k * k) + 4 * k + 2 := by
        rw [Nat.mul_add, Nat.add_mul]; omega
      simp only [List.foldl_cons, List.foldl_nil] at later ⊢
      omega

/-- **No linear bound holds for the arm ISS-0200 removed**: whatever the numerals of the bound, the scan of
some file of empty strings costs more. -/
theorem rescan_unbounded (fileId : ConcreteSpec.Core.FileId) (A B : Nat) :
    ∃ k, A * (emptyStrings k).length + B <
      (tokensLoop rescanSpell fileId (emptyStrings k).length (emptyStrings k) {} false []).cost := by
  refine ⟨A + B + 1, Nat.lt_of_lt_of_le ?_ (rescan_quadratic fileId _ _ _ _ ?_)⟩
  · rw [emptyStrings_length]
    have wide : A * (2 * (A + B + 1) + 1) = 2 * (A * (A + B + 1)) + A := by
      rw [Nat.mul_succ, Nat.mul_left_comm]
    have split : (A + B + 1) * (A + B + 1) = A * (A + B + 1) + (B + 1) * (A + B + 1) := by
      rw [Nat.add_assoc A B 1, Nat.add_mul]
    have rest : A + B + 1 ≤ (B + 1) * (A + B + 1) := Nat.le_mul_of_pos_left _ (Nat.succ_pos B)
    omega
  · rw [emptyStrings_length]; omega

/-- The bytes of `emptyStrings k` are ASCII: each decodes to itself. -/
theorem emptyStrings_decodes (k : Nat) :
    ConcreteSpec.Surface0.Utf8.Decodes ((emptyStrings k).map UInt8.ofNat) (emptyStrings k) := by
  have one (c : Nat) (ascii : Borrow.isScalar [c] = true) (small : c < 256) {bs cs}
      (rest : ConcreteSpec.Surface0.Utf8.Decodes bs cs) : ConcreteSpec.Surface0.Utf8.Decodes (UInt8.ofNat c :: bs) (c :: cs) := by
    have := ConcreteSpec.Surface0.Utf8.Decodes.cons (s := c) (chunk := [UInt8.ofNat c])
      ⟨by simpa [ConcreteSpec.Surface0.Utf8.One, Nat.mod_eq_of_lt small] using ascii,
       by simp [Nat.mod_eq_of_lt small]⟩ rest
    simpa using this
  induction k with
  | zero => exact one 64 (by decide) (by decide) .nil
  | succ k ih => exact one 34 (by decide) (by decide) (one 34 (by decide) (by decide) ih)

/-- No scalar of `emptyStrings k` is one a source refuses. -/
theorem emptyStrings_allowed (k : Nat) : ∀ c ∈ emptyStrings k, c ≠ 0 ∧ c ≠ 0xFEFF := by
  induction k with
  | zero => simp [emptyStrings]
  | succ k ih => intro c member; simp only [emptyStrings, List.mem_cons] at member; rcases member with rfl | rfl | member <;> first | decide | exact ih c member

/-- A one-file project holding `k` empty string literals and a final `@`. -/
def rescanSource (k : Nat) : StageInterface.Source :=
  ⟨Core.SourcePathSpan.Project.singleton Core.mainSourcePath
    (Core.SourceText.ofBytes ((emptyStrings k).map UInt8.ofNat)), ⟨0⟩, StageInterface.slice0⟩

/-- The file's scalars are `emptyStrings k` again. -/
theorem rescanSource_bytes (k : Nat) :
    (Core.SourceText.ofBytes ((emptyStrings k).map UInt8.ofNat)).bytes = emptyStrings k := by
  have small : ∀ c ∈ emptyStrings k, c < 256 := by
    induction k with
    | zero => simp [emptyStrings]
    | succ k ih => intro c member; simp only [emptyStrings, List.mem_cons] at member; rcases member with rfl | rfl | member <;> first | decide | exact ih c member
  simp only [Core.SourceText.ofBytes, List.map_map]
  conv => rhs; rw [← List.map_id (emptyStrings k)]
  exact List.map_congr_left fun c member => by simp [Nat.mod_eq_of_lt (small c member)]

theorem rescanSource_entryBytes (k : Nat) : entryBytes (rescanSource k) = (emptyStrings k).length := by
  show (Core.SourceText.ofBytes ((emptyStrings k).map UInt8.ofNat)).bytes.length = _
  rw [rescanSource_bytes]

/-- The lossless scan of a file that decodes to `cs` pays at least for the token loop over `cs`. -/
theorem lexLosslessWork_cost_ge (spell : StringSpelling) (exact' : spell.Exact) (src : ByteArray)
    (bytes : List UInt8) (listed : src.data.toList = bytes) (fileId : Core.FileId) {cs : List Nat}
    (decoded : checkSource bytes = .ok cs) :
    (tokensLoop spell fileId cs.length cs {} false []).cost ≤
      (lexLosslessWork spell exact' src bytes listed fileId).cost := by
  simp only [lexLosslessWork, work_bind_cost, WorkM.attach]
  split
  · rename_i e found _
    rw [checkSourceWork_result, decoded] at found
    cases found
  · rename_i cs' found _
    rw [checkSourceWork_result, decoded] at found
    cases found
    simp only [work_bind_cost, lengthWork_result]
    split <;> simp only [work_pure_cost] <;> omega

/-- The registered lexer pays at least for the token loop over its entry file's scalars. -/
theorem lexStreamWith_cost_ge (spell : StringSpelling) (exact' : spell.Exact)
    (source : StageInterface.Source) (file : Core.SourcePathSpan.File)
    (found : source.project.fileAt source.entryFile = some file) {cs : List Nat}
    (decoded : checkSource (file.source.bytes.map UInt8.ofNat) = .ok cs) :
    (tokensLoop spell source.entryFile cs.length cs {} false []).cost ≤
      (lexStreamWith spell exact' source).cost := by
  simp only [lexStreamWith, work_bind_cost]
  split
  · rename_i missing; rw [found] at missing; cases missing
  · rename_i file' found'
    rw [found] at found'
    cases found'
    simp only [work_bind_cost, WorkM.attach, lexFileWork, mapWork_result]
    have scan := lexLosslessWork_cost_ge spell exact' (byteArrayWork (file.source.bytes.map UInt8.ofNat)).result
      _ (by rw [byteArrayWork_result]) source.entryFile decoded
    omega

/-- **No bound linear in the file's bytes holds for the arm ISS-0200 removed**: with `rescanSpell` in
place of `consumedSpell`, some file costs the registered lexer more than the bound of
`lexStreamBounded` allows. -/
theorem rescan_not_bounded :
    ¬ ∀ source, (lexStreamWith rescanSpell rescanSpell_exact source).cost ≤ 658 * entryBytes source + 1 := by
  intro bounded
  obtain ⟨k, over⟩ := rescan_unbounded ⟨0⟩ 658 1
  have decoded : checkSource
      ((Core.SourceText.ofBytes ((emptyStrings k).map UInt8.ofNat)).bytes.map UInt8.ofNat) = .ok (emptyStrings k) := by
    rw [rescanSource_bytes]
    exact checkSource_complete (emptyStrings_decodes k) (emptyStrings_allowed k)
  have scan := lexStreamWith_cost_ge rescanSpell rescanSpell_exact (rescanSource k) _ rfl decoded
  have limit := bounded (rescanSource k)
  rw [rescanSource_entryBytes] at limit
  exact absurd (Nat.le_trans scan limit) (Nat.not_le_of_lt over)

/-! ## What compiled code runs

The compiler replaces each entry of the scanner by the result of a `BoundedWork` built from its charged
form and that form's bound, wherever this module is imported: the scan that runs is the scan whose charge is
bounded, and `lexStream`'s own definition is what theorems are about. -/

/-- The charged lexer, the lexer it computes and its bound. -/
def lexStreamBounded :
    BoundedWork lexStream fun source => 658 * entryBytes source + 1 :=
  ⟨lexStreamWork, lexStreamWork_result, lexStreamWork_cost⟩

/-- The code of `lexStream` (`lexStream_eq_run`). -/
def lexStreamRun (source : ConcreteSpec.StageInterface.Source) :
    Except Concrete.Interfaces.LexRefusal ConcreteSpec.StageInterface.TokenStream :=
  lexStreamBounded.run source

@[csimp] theorem lexStream_eq_run : @lexStream = @lexStreamRun := lexStreamBounded.run_eq.symm

theorem lexLosslessEntryWork_cost (src : ByteArray) (fileId : ConcreteSpec.Core.FileId) :
    (lexLosslessEntryWork src fileId).cost ≤ 639 * src.size := by
  have scan := lexLosslessWork_cost src src.data.toList rfl fileId
  simp only [lexLosslessEntryWork, work_bind_cost, WorkM.attach, WorkM.charge_cost, toListWork_cost,
    toListWork_result, Array.length_toList] at scan ⊢
  simp only [ByteArray.size] at *
  omega

/-- The charged lossless scanner of one file, the scanner it computes and its bound. -/
def lexLosslessBounded (fileId : ConcreteSpec.Core.FileId) :
    BoundedWork (lexLossless · fileId) fun src => 639 * src.size :=
  ⟨(lexLosslessEntryWork · fileId), (lexLosslessEntryWork_result · fileId), (lexLosslessEntryWork_cost · fileId)⟩

/-- The code of `lexLossless` (`lexLossless_eq_run`). -/
def lexLosslessRun (src : ByteArray) (fileId : ConcreteSpec.Core.FileId) : Except Refusal LosslessStream :=
  (lexLosslessBounded fileId).run src

@[csimp] theorem lexLossless_eq_run : @lexLossless = @lexLosslessRun :=
  funext fun src => funext fun fileId => (congrFun (lexLosslessBounded fileId).run_eq src).symm

/-- The code of `lex` (`lex_eq_run`): the tokens of the bounded lossless scan. -/
def lexRun (src : ByteArray) (fileId : ConcreteSpec.Core.FileId) : Except Refusal (List Token) :=
  (lexLosslessRun src fileId).map LosslessStream.parserView

@[csimp] theorem lex_eq_run : @lex = @lexRun :=
  funext fun src => funext fun fileId =>
    congrArg (Except.map LosslessStream.parserView) (congrFun (congrFun lexLossless_eq_run src) fileId)

end Concrete.Lex
