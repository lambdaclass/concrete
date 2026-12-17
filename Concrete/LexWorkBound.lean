import Concrete.LexWork

/-!
# The registered lexer's charge is linear in the source's bytes

`lexStreamWork_cost`: the charge `Lex.lexStreamWork` attaches to the production scan is at most
`650 * n + 2` for a file of `n` bytes, whether the scan accepts or refuses. A token costs a
multiple of its own length (`nextTokenWork_cost`): that is what the string arm before ISS-0200 broke,
and `rescanSpell_cost_ge` states its charge on one empty literal from below, by what is left of the
file.
-/

namespace Concrete.Lex
open ConcreteSpec ConcreteSpec.Surface0

/-! ## List passes -/

section ListPasses
variable {α β : Type}

@[simp] theorem lengthWork_cost (cells : List α) : (lengthWork cells).cost = cells.length := by
  induction cells with
  | nil => rfl
  | cons _ _ ih => simp [lengthWork, work_bind_cost, work_pure_cost, ih, Nat.add_comm]

@[simp] theorem mapWork_cost (f : α → β) (cells : List α) : (mapWork f cells).cost = cells.length := by
  induction cells with
  | nil => rfl
  | cons _ _ ih => simp [mapWork, work_bind_cost, work_pure_cost, ih, Nat.add_comm]

theorem mapMeasured_cost (f : α → WorkM β) (cells : List α) :
    (mapMeasured f cells).cost = cells.length + (cells.map fun a => (f a).cost).sum := by
  induction cells with
  | nil => rfl
  | cons _ _ ih =>
    simp only [mapMeasured, work_bind_cost, work_pure_cost, ih, WorkM.charge_cost, List.length_cons,
      List.map_cons, List.sum_cons]
    omega

@[simp] theorem foldlWork_cost (f : β → α → β) (acc : β) (cells : List α) :
    (foldlWork f acc cells).cost = cells.length := by
  induction cells generalizing acc with
  | nil => rfl
  | cons _ _ ih => simp [foldlWork, work_bind_cost, ih, Nat.add_comm]

@[simp] theorem appendWork_cost (front tail : List α) : (appendWork front tail).cost = front.length := by
  induction front with
  | nil => rfl
  | cons _ _ ih => simp [appendWork, work_bind_cost, work_pure_cost, ih, Nat.add_comm]

theorem splitAtWork_cost (n : Nat) (cells : List α) :
    (splitAtWork n cells).cost = min n cells.length := by
  induction cells generalizing n with
  | nil => cases n <;> simp [splitAtWork, work_pure_cost]
  | cons _ _ ih =>
    cases n with
    | zero => simp [splitAtWork, work_pure_cost]
    | succ n =>
      simp only [splitAtWork, work_bind_cost, work_pure_cost, ih, WorkM.charge_cost, List.length_cons]
      omega

theorem pushWork_cost (cells : List α) (acc : Array α) : (pushWork cells acc).cost = cells.length := by
  induction cells generalizing acc with
  | nil => rfl
  | cons _ _ ih => simp [pushWork, work_bind_cost, ih, Nat.add_comm]

@[simp] theorem toArrayWork_cost (cells : List α) : (toArrayWork cells).cost = cells.length :=
  pushWork_cost ..

@[simp] theorem toListWork_cost (cells : Array α) : (toListWork cells).cost = cells.size := rfl

end ListPasses

/-! ## Decoding -/

theorem decodeFuelWork_cost (source : Bool) (fuel off : Nat) (input : List UInt8) (acc : List Nat) :
    (decodeFuelWork source fuel off input acc).cost ≤ 10 * input.length + acc.length := by
  induction fuel generalizing off input acc with
  | zero => cases input <;> simp [decodeFuelWork, work_bind_cost, work_pure_cost]
  | succ fuel ih =>
    cases input with
    | nil => simp [decodeFuelWork, work_bind_cost, work_pure_cost]
    | cons a bs =>
      simp only [decodeFuelWork, work_bind_cost, decodeStepWork, work_bind_result, work_pure_result,
        work_pure_cost, WorkM.charge_cost]
      have many : (a :: bs).length = bs.length + 1 := rfl
      cases decodeStep off (a :: bs) with
      | error => simp only [work_pure_cost]; omega
      | ok s =>
        dsimp only
        split
        · simp only [work_pure_cost]; omega
        · split
          · simp only [work_pure_cost]; omega
          · have next := ih (off + (lengthWork s.chunk).result) s.rest (s.value :: acc)
            have split := congrArg List.length s.split
            have some' : 0 < s.chunk.length := List.length_pos_iff.mpr (encodes_nonempty s.encodes)
            simp only [List.length_append, List.length_cons] at split next
            simp only [work_bind_cost, lengthWork_cost, List.length_cons]
            omega

theorem checkSourceWork_cost (bytes : List UInt8) : (checkSourceWork bytes).cost ≤ 11 * bytes.length := by
  have scan := decodeFuelWork_cost true bytes.length 0 bytes []
  simp only [checkSourceWork, work_bind_cost, lengthWork_cost, lengthWork_result, List.length_nil] at *
  omega

theorem decodes_length {bytes : List UInt8} {cs : List Nat} (h : Utf8.Decodes bytes cs) :
    cs.length ≤ bytes.length := by
  induction h with
  | nil => exact Nat.le_refl _
  | cons enc _ ih =>
    have := List.length_pos_iff.mpr (encodes_nonempty enc)
    simp only [List.length_cons, List.length_append]
    omega

/-! ## Token classes -/

theorem scanIdentBodyWork_cost (cs : List Nat) :
    (scanIdentBodyWork cs).cost ≤ (scanIdentBody cs).1.length + 1 := by
  induction cs with
  | nil => exact Nat.zero_le _
  | cons c cs ih =>
    simp only [scanIdentBodyWork, scanIdentBody, work_bind_cost, WorkM.charge_cost]
    split
    · simp only [work_bind_cost, work_pure_cost, List.length_cons]; omega
    · simp [work_pure_cost]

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
    (identifierWork cs).cost ≤ ((identifier cs).map fun out => out.1.length).getD 0 + 1 := by
  cases cs with
  | nil => exact Nat.zero_le _
  | cons c cs =>
    have scan := scanIdentBodyWork_cost cs
    simp only [identifierWork, identifier, work_bind_cost, WorkM.charge_cost]
    split
    · simp only [work_bind_cost, work_pure_cost, Option.map_some, Option.getD_some, List.length_cons]; omega
    · simp [work_pure_cost]

theorem writeWork_cost (cs : List Char) : (writeWork cs).cost ≤ 4 * cs.length := by
  induction cs with
  | nil => exact Nat.zero_le _
  | cons c cs ih =>
    have := c.utf8Size_le_four
    simp only [writeWork, work_bind_cost, WorkM.charge_cost, List.length_cons]
    omega

theorem scalarTextWork_cost (cs : List Nat) : (scalarTextWork cs).cost ≤ 5 * cs.length := by
  have := writeWork_cost (cs.map Char.ofNat)
  simp only [scalarTextWork, work_bind_cost, work_pure_cost, mapWork_cost, mapWork_result,
    List.length_map] at *
  omega

theorem lookupWork_cost {α : Type} (name : String) (table : List (String × α)) :
    (lookupWork name table).cost ≤ (table.map fun entry => 1 + entry.1.utf8ByteSize).sum := by
  induction table with
  | nil => exact Nat.zero_le _
  | cons entry rest ih =>
    simp only [lookupWork, work_bind_cost, WorkM.charge_cost, List.map_cons, List.sum_cons]
    split
    · simp only [work_pure_cost]; omega
    · omega

/-- What looking a word up in the whole word table can cost. -/
theorem wordValueWork_cost (name : String) : (wordValueWork name).cost ≤ 400 := by
  have table : (wordTokens.map fun entry => 1 + entry.1.utf8ByteSize).sum ≤ 400 := by decide
  exact Nat.le_trans (lookupWork_cost name wordTokens) table

theorem boundedDigitsWork_cost (radix : Radix) (budget : Nat) (input : List Nat) :
    (boundedDigitsWork radix budget input).cost ≤
      match boundedDigits radix budget input with
      | some out => out.1.length + 1
      | none => input.length := by
  induction input generalizing budget with
  | nil => cases budget <;> exact Nat.zero_le _
  | cons c cs ih =>
    cases budget with
    | zero =>
      simp only [boundedDigitsWork, boundedDigits, work_bind_cost, WorkM.charge_cost]
      split <;> simp [work_pure_cost]
    | succ budget =>
      have next := ih budget
      simp only [boundedDigitsWork, boundedDigits, work_bind_cost, WorkM.charge_cost]
      split
      · simp only [work_bind_cost, work_pure_cost]
        cases found : boundedDigits radix budget cs with
        | none =>
          rw [found] at next
          exact Nat.add_comm 1 _ ▸ Nat.succ_le_succ next
        | some out =>
          rw [found] at next
          exact Nat.add_comm 1 _ ▸ Nat.succ_le_succ next
      · simp [work_pure_cost]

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

theorem prefixRestWork_cost (token input : List Nat) : (prefixRestWork token input).cost ≤ token.length := by
  induction token generalizing input with
  | nil => cases input <;> exact Nat.zero_le _
  | cons a token ih =>
    cases input with
    | nil => simp [prefixRestWork, work_bind_cost, work_pure_cost]
    | cons b input =>
      have next := ih input
      simp only [prefixRestWork, work_bind_cost, WorkM.charge_cost, List.length_cons]
      split
      · omega
      · simp only [work_pure_cost]; omega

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

theorem longestMatchAuxWork_cost {widest : Nat} (input : List Nat) (table : List (List Nat))
    (bounded : ∀ token ∈ table, token.length ≤ widest) :
    (longestMatchAuxWork input table).cost ≤ (3 * widest + 1) * table.length := by
  induction table with
  | nil => exact Nat.zero_le _
  | cons token table ih =>
    have tail : ∀ other ∈ table, other.length ≤ widest :=
      fun other member => bounded other (List.mem_cons_of_mem _ member)
    have rest := ih tail
    have head := bounded token List.mem_cons_self
    have trial := prefixRestWork_cost token input
    have width := longestMatchAux_width input table tail
    simp only [longestMatchAuxWork, work_bind_cost, WorkM.charge_cost, prefixRestWork_result,
      List.length_cons, Nat.mul_succ]
    split
    · omega
    · split
      · omega
      · simp only [work_bind_cost, longestMatchAuxWork_result]
        split
        · simp only [work_pure_cost]; omega
        · rename_i found
          rw [found] at width
          simp only [Option.map_some, Option.getD_some] at width
          simp only [work_bind_cost, work_pure_cost, lengthWork_cost]
          omega

theorem punctuationTokenWork_cost (input : List Nat) : (punctuationTokenWork input).cost ≤ 150 := by
  have widths : ∀ token ∈ punctuationScalars, token.length ≤ 2 := by decide
  have entries : punctuationScalars.length = 13 := by decide
  have table : (punctuation.map fun entry => 1 + entry.1.utf8ByteSize).sum ≤ 27 := by decide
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
    simp only [work_bind_cost, work_pure_cost, WorkM.charge_cost, count]
    omega

/-- What a string scan of `input` may cost: three units for each scalar it consumes, and for a
refusal the same over the whole input. -/
def stringScanUnits (length : Nat) : Except (StringError × Nat) (List Nat × List Nat × List Nat) → Nat
  | .ok out => 3 * out.1.length
  | .error _ => 3 * length + 2

private theorem stringPrepend_units {raw : List Nat} {c spent : Nat} {input : List Nat}
    (ih : spent ≤ stringScanUnits input.length (stringBody input)) :
    3 * raw.length + spent ≤
      stringScanUnits (raw.length + input.length) (stringPrepend raw c (stringBody input)) := by
  cases scanned : stringBody input with
  | ok out =>
    obtain ⟨taken, decoded, rest⟩ := out
    rw [scanned] at ih
    simp only [stringPrepend, stringScanUnits, List.length_append] at *
    omega
  | error e =>
    rw [scanned] at ih
    simp only [stringPrepend, stringScanUnits] at *
    omega

theorem stringBodyWork_cost (cs : List Nat) :
    (stringBodyWork cs).cost ≤ stringScanUnits cs.length (stringBody cs) := by
  induction cs using stringBody.induct with
  | case1 | case2 | case5 =>
    simp [stringBodyWork, stringBody, work_bind_cost, work_pure_cost, stringScanUnits]
  | case3 escaped input decoded found ih =>
    have step := stringPrepend_units (raw := [92, escaped]) (c := decoded) ih
    rw [show [92, escaped].length + input.length = (92 :: escaped :: input).length by simp; omega] at step
    simp only [stringBodyWork, stringBody, found, work_bind_cost, stringPrependWork, work_pure_cost,
      WorkM.charge_cost]
    simp only [List.length_cons, List.length_nil] at *
    omega
  | case4 escaped input absent =>
    simp only [stringBodyWork, stringBody, absent, work_bind_cost, work_pure_cost, WorkM.charge_cost,
      stringScanUnits]
    omega
  | case6 c input notQuote notEscape notEnd raw =>
    have unfolded : stringBodyWork (c :: input) =
        (do WorkM.charge 1; return .error (.rawForbidden c, 0)) := by
      cases input <;> simp [stringBodyWork, raw]
    have refused : stringBody (c :: input) = .error (.rawForbidden c, 0) := by
      cases input <;> simp [stringBody, raw]
    rw [unfolded, refused]
    simp only [work_bind_cost, work_pure_cost, WorkM.charge_cost, stringScanUnits]
    omega
  | case7 c input notQuote notEscape notEnd raw ih =>
    have unfolded : stringBodyWork (c :: input) =
        (do WorkM.charge 1; stringPrependWork [c] c (← stringBodyWork input)) := by
      cases input <;> simp [stringBodyWork, raw]
    have scanned : stringBody (c :: input) = stringPrepend [c] c (stringBody input) := by
      cases input <;> simp [stringBody, raw]
    have step := stringPrepend_units (raw := [c]) (c := c) ih
    rw [show [c].length + input.length = (c :: input).length by simp; omega] at step
    rw [unfolded, scanned]
    simp only [work_bind_cost, stringPrependWork, work_pure_cost, WorkM.charge_cost]
    simp only [List.length_cons, List.length_nil] at *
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
    (labelWork cs).cost ≤ ((label cs).map fun out => out.1.length).getD 0 + 2 := by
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
    (literalFailureWork fileId pos input offset width issue).cost ≤ 4 * input.length := by
  simp only [literalFailureWork, work_bind_cost, work_pure_cost, splitAtWork_cost, splitAtWork_result,
    foldlWork_cost, List.splitAt_eq, List.length_take, List.length_drop]
  omega

theorem byteFailureWork_cost (fileId : ConcreteSpec.Core.FileId) (pos : Position) (input : List Nat)
    (reason : ByteError) : (byteFailureWork fileId pos input reason).cost ≤ 4 * input.length :=
  literalFailureWork_cost ..

/-- The scalars an integer refusal cites beyond its digits. -/
def suffixScalars : IntegerError → Nat
  | .invalidSuffix suffix => suffix.length
  | _ => 0

theorem integerFailureWork_cost (fileId : ConcreteSpec.Core.FileId) (pos : Position) (input : List Nat)
    (radix : Radix) (digits : List Nat) (reason : IntegerError) :
    (integerFailureWork fileId pos input radix digits reason).cost ≤
      4 * input.length + digits.length + suffixScalars reason := by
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
    (digitRunFailureWork fileId pos input radix digitInput limit).cost ≤ 4 * input.length + 4 := by
  simp only [digitRunFailureWork, work_bind_cost, WorkM.charge_cost]
  split
  · have := integerFailureWork_cost fileId pos input radix [] .leadingZero
    simp only [List.length_nil, suffixScalars] at this
    omega
  · have := literalFailureWork_cost fileId pos input (radix.basePrefix.length + limit) 1 (.digitLimit limit)
    omega

theorem unrecognizedTokenWork_cost (fileId : ConcreteSpec.Core.FileId) (pos : Position) (input : List Nat) :
    (unrecognizedTokenWork fileId pos input).cost ≤ 4 * input.length + 2 := by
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
      (scanIdentBody digitOut.2).1.length + 3 * digitOut.1.length + 45 := by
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
          appendWork_result, List.length_append]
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

/-- The scalars a token's charge is measured against: its own, or for a refusal the input's. -/
def tokenScalars (input : List Nat) : Except Refusal (LosslessValue × List Nat × List Nat) → Nat
  | .ok token => token.2.1.length
  | .error _ => input.length

/-- **A token costs a multiple of its own length**, and a refusal a multiple of what is left. -/
theorem nextTokenWork_cost (fileId : ConcreteSpec.Core.FileId) (input : List Nat) (pos : Position) :
    (nextTokenWork consumedSpell fileId input pos).cost ≤
      10 * tokenScalars input (nextToken fileId input pos) + 600 := by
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
    have digitsRead := boundedDigitsWork_cost (splitRadix input).1 integerDigitLimit (splitRadix input).2
    have whole := congrArg List.length (splitRadix_spec input)
    simp only [List.length_append] at whole
    simp only [work_bind_cost, work_bind_result, boundedDigitsWork_result, WorkM.charge_cost]
    cases bounded : boundedDigits (splitRadix input).1 integerDigitLimit (splitRadix input).2 with
    | none =>
      rw [bounded] at digitsRead
      have render := digitRunFailureWork_cost fileId pos input (splitRadix input).1 (splitRadix input).2
        integerDigitLimit
      simp only [work_bind_cost, work_bind_result, work_pure_cost, work_pure_result, tokenScalars] at *
      omega
    | some digits =>
      rw [bounded] at digitsRead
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
        simp only [work_bind_cost, work_bind_result, work_pure_cost, work_pure_result, tokenScalars]
        omega
      | ok out =>
        cases out with
        | some token =>
          have lexeme := finishIntegerDigits_lexeme found
          simp only [work_pure_cost, work_pure_result, tokenScalars]
          omega
        | none =>
          obtain ⟨noDigits, noSuffix⟩ := no_integer noWord bounded found
          rw [noDigits, noSuffix] at finish
          rw [noDigits] at digitsRead
          simp only [List.length_nil] at finish digitsRead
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

theorem tokensWork_cost (fileId : ConcreteSpec.Core.FileId) (fuel : Nat) (input : List Nat) (pos : Position)
    (comment : Bool) (acc : List Piece) :
    (tokensWork consumedSpell fileId fuel input pos comment acc).cost ≤ 616 * input.length + acc.length := by
  induction fuel generalizing input pos comment acc with
  | zero => cases input <;> simp [tokensWork, work_bind_cost, work_pure_cost]
  | succ fuel ih =>
    have recorded (stop : Position) : (recordSpace fileId pos stop acc).length ≤ acc.length + 1 := by
      unfold recordSpace; split <;> simp
    have extended (stop : Position) : (extendComment fileId pos stop acc).length ≤ acc.length + 1 := by
      unfold extendComment; split <;> simp
    cases input with
    | nil => simp [tokensWork, work_bind_cost, work_pure_cost]
    | cons c cs =>
      simp only [tokensWork, work_bind_cost, WorkM.charge_cost]
      have size : (c :: cs).length = cs.length + 1 := rfl
      split
      · split
        · have next := ih cs (pos.advance c) true (extendComment fileId pos (pos.advance c) acc)
          have := extended (pos.advance c)
          omega
        · simp only [work_pure_cost]; omega
      · split
        · have next := ih cs (pos.advance c) false (recordSpace fileId pos (pos.advance c) acc)
          have := recorded (pos.advance c)
          omega
        · split
          · rename_i rest same
            cases same
            refine Nat.le_trans (Nat.add_le_add_left (ih ..) _) ?_
            simp only [List.length_cons]
            omega
          · have token := nextTokenWork_cost fileId (c :: cs) pos
            simp only [work_bind_cost, nextTokenWork_result consumedSpell_exact]
            cases scanned : nextToken fileId (c :: cs) pos with
            | error => rw [scanned] at token; simp only [work_pure_cost, tokenScalars] at *; omega
            | ok triple =>
              obtain ⟨value, lexeme, rest⟩ := triple
              rw [scanned] at token
              obtain ⟨split, some'⟩ := token_split (nextToken_sound scanned)
              have split := congrArg List.length split
              have some' := List.length_pos_iff.mpr some'
              have next := ih rest (foldlWork Position.advance pos lexeme).result false
                (.token value (pos.span (foldlWork Position.advance pos lexeme).result fileId) :: acc)
              simp only [work_bind_cost, foldlWork_cost, tokenScalars, List.length_append,
                List.length_cons] at *
              omega

theorem encodingFailureWork_cost (src : ByteArray) (fileId : ConcreteSpec.Core.FileId) (error : DecodeError) :
    (encodingFailureWork src fileId error).cost ≤ 5 * src.data.toList.length := by
  simp only [encodingFailureWork, work_bind_cost, work_pure_cost, splitAtWork_cost, splitAtWork_result,
    foldlWork_cost, List.splitAt_eq, List.length_take, List.length_drop, toListWork_cost, toListWork_result,
    Array.length_toList]
  omega

theorem lexLosslessWork_cost (src : ByteArray) (fileId : ConcreteSpec.Core.FileId) :
    (lexLosslessWork consumedSpell consumedSpell_exact src fileId).cost ≤
      630 * src.data.toList.length := by
  have decode := checkSourceWork_cost (toListWork src.data).result
  simp only [lexLosslessWork, work_bind_cost, WorkM.attach]
  rw [toListWork_cost, ← Array.length_toList]
  simp only [toListWork_result] at decode ⊢
  split
  · rename_i e _ _
    have render := encodingFailureWork_cost src fileId e
    simp only [work_bind_cost, work_pure_cost]
    omega
  · rename_i cs found decoded
    have short : cs.length ≤ src.data.toList.length := by
      have ran : checkSource src.data.toList = .ok cs := by
        rw [← checkSourceWork_result]; simpa only [toListWork_result] using found
      exact decodes_length (checkSource_sound ran).1
    have scan := tokensWork_cost fileId (lengthWork cs).result cs {} false []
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

/-- The pieces of a stream are no more than its bytes, and their copies move no more than nine bytes
for each byte of the source. -/
theorem PieceStream.copies {fileId : ConcreteSpec.Core.FileId} {pos : Position} {bytes : List UInt8}
    {scalars : List Nat} {pieces : List Piece} (h : PieceStream fileId pos bytes scalars pieces) :
    pieces.length ≤ bytes.length ∧ (pieces.map Bridge.pieceBytes).sum ≤ 9 * bytes.length := by
  induction h with
  | nil => exact ⟨Nat.le_refl _, Nat.zero_le _⟩
  | @cons pos chunk bytes spelling suffix piece rest decoded meaning _ ih =>
    have width : piece.span.stop - piece.span.start = chunk.length := by
      rw [meaning.span_eq]
      simp only [Position.span, decoded_width decoded]
      omega
    have short := decodes_length decoded
    have some' := List.length_pos_iff.mpr meaning.spelling_nonempty
    have copied : Bridge.pieceBytes piece ≤ 9 * chunk.length := by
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

@[simp] theorem groupWork_cost (pieces : List RetainedPiece) : (groupWork pieces).cost = pieces.length := by
  induction pieces with
  | nil => rfl
  | cons _ _ ih => simp [groupWork, work_bind_cost, work_pure_cost, ih, Nat.add_comm]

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
    (retainWork source stream).cost ≤ 18 * stream.source.data.toList.length + 1 := by
  obtain ⟨_, meaning⟩ := stream.meaning
  obtain ⟨few, copies⟩ := meaning.copies
  have count := group_count (stream.pieces.attach.map (retainPiece stream))
  have each : (stream.pieces.attach.map fun piece => (retainPieceWork stream piece).cost).sum =
      stream.pieces.length + (stream.pieces.map pieceBytes).sum := by
    have split (pieces : List Piece) :
        (pieces.map fun piece => 1 + pieceBytes piece).sum = pieces.length + (pieces.map pieceBytes).sum := by
      induction pieces with
      | nil => rfl
      | cons _ _ ih => simp only [List.map_cons, List.sum_cons, List.length_cons, ih]; omega
    rw [← split]
    conv => rhs; rw [← List.attach_map_subtype_val stream.pieces]
    rw [List.map_map]
    rfl
  simp only [List.length_map, List.length_attach] at count
  have kept : (mapMeasured (retainPieceWork stream) stream.pieces.attach).result =
      stream.pieces.attach.map (retainPiece stream) := mapMeasured_result ..
  have rows (entries : List (List RawPiece × RetainedToken)) :
      (mapMeasured (fun entry => toArrayWork entry.1) entries).result.length = entries.length := by simp
  simp only [retainWork, work_bind_cost, lengthWork_cost, mapMeasured_cost, kept, rows, List.length_attach, each,
    groupWork_cost, groupWork_result, List.length_map, Runs.streamWork,
    mapWork_cost, mapWork_result, toArrayWork_cost, toArrayWork_result, appendWork_cost, appendWork_result,
    work_pure_cost, List.length_append, List.length_cons, List.length_nil]
  omega

end Bridge

/-! ## The registered lexer -/

/-- The bytes of the file a source's run starts from; none when the project has no such file. -/
def entryBytes (source : ConcreteSpec.StageInterface.Source) : Nat :=
  ((source.project.fileAt source.entryFile).map fun file => file.source.bytes.length).getD 0

/-- **The registered lexer's charge is linear in the bytes of the file it scans**, whether it accepts
or refuses. -/
theorem lexStreamWork_cost (source : ConcreteSpec.StageInterface.Source) :
    (lexStreamWork source).cost ≤ 650 * entryBytes source + 2 := by
  simp only [lexStreamWork, lexStreamWith, entryBytes, work_bind_cost, WorkM.charge_cost]
  cases source.project.fileAt source.entryFile with
  | none => exact Nat.le_add_left _ _
  | some file =>
    have scan := lexLosslessWork_cost ⟨(file.source.bytes.map UInt8.ofNat).toArray⟩ source.entryFile
    simp only [List.length_map] at scan
    simp only [work_bind_cost, mapWork_cost, mapWork_result, toArrayWork_cost,
      toArrayWork_result, List.length_map, WorkM.attach, Option.map_some, Option.getD_some]
    split
    · rename_i stream found _
      have scanned : lexLossless ⟨(file.source.bytes.map UInt8.ofNat).toArray⟩ source.entryFile = .ok stream := by
        rw [← lexLosslessWork_result consumedSpell_exact]
        simpa only [toArrayWork_result] using found
      have kept := Bridge.retainWork_cost source stream
      rw [(lexLossless_origin scanned).1] at kept
      simp only [List.length_map] at kept
      simp only [work_bind_cost, work_pure_cost]
      omega
    · simp only [work_pure_cost]
      omega

/-! ## The arm ISS-0200 removed

With `rescanSpell` in place of `consumedSpell` and nothing else changed, the scan gives the same
tokens (`lexStreamWith_result`) and its charge on `k` empty literals grows with `k * k`
(`rescan_quadratic`), so no linear bound holds (`rescan_unbounded`). -/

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
  unfold nextTokenWork
  simp only [work_bind_cost, identifierWork_result, identifier_of_not_start
    (show ¬ IdentStart 34 by decide), boundedDigitsWork_result, finishIntegerDigitsWork_result,
    splitRadix_of_not_zero (show (34 : Nat) ≠ 48 by decide),
    boundedDigits_of_not_digit (show ¬ BaseDigit .decimal 34 by decide), finishIntegerDigits_nil,
    punctuationTokenWork_result, noPunct, stringBodyWork_result, scanned]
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
    2 * (k * k) ≤ (tokensWork rescanSpell fileId fuel (emptyStrings k) pos false acc).cost := by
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
      have next := ih fuel (foldlWork Position.advance pos [34, 34]).result
        (.token (.stringLiteral (scalarText [])) (pos.span (foldlWork Position.advance pos [34, 34]).result fileId) :: acc)
        (by omega)
      have length := emptyStrings_length k
      have notSpace : whitespace? 34 = false := by decide
      simp only [emptyStrings, tokensWork, work_bind_cost, Bool.false_and, Bool.false_eq_true, ↓reduceIte,
        notSpace, found]
      have square : 2 * ((k + 1) * (k + 1)) = 2 * (k * k) + 4 * k + 2 := by
        rw [Nat.mul_add, Nat.add_mul]; omega
      omega

/-- **No linear bound holds for the arm ISS-0200 removed**: for any numerals, some file of empty
strings costs its scan more. -/
theorem rescan_unbounded (fileId : ConcreteSpec.Core.FileId) (A B : Nat) :
    ∃ k, A * (emptyStrings k).length + B <
      (tokensWork rescanSpell fileId (emptyStrings k).length (emptyStrings k) {} false []).cost := by
  refine ⟨A + B + 1, Nat.lt_of_lt_of_le ?_ (rescan_quadratic fileId _ _ _ _ ?_)⟩
  · rw [emptyStrings_length]
    have wide : A * (2 * (A + B + 1) + 1) = 2 * (A * (A + B + 1)) + A := by
      rw [Nat.mul_succ, Nat.mul_left_comm]
    have split : (A + B + 1) * (A + B + 1) = A * (A + B + 1) + (B + 1) * (A + B + 1) := by
      rw [Nat.add_assoc A B 1, Nat.add_mul]
    have rest : A + B + 1 ≤ (B + 1) * (A + B + 1) := Nat.le_mul_of_pos_left _ (Nat.succ_pos B)
    omega
  · rw [emptyStrings_length]; omega

end Concrete.Lex
