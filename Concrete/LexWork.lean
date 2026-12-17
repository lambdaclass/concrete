import Concrete.Lex

/-!
# The registered lexer with a charge for the work it does

`lexStreamWork` is the production scanner `Lex.lexStream` with a charge attached to each unit of
work where the work is done, in the charge type the later stages already use
(`ConcreteSpec.WorkM`). `lexStreamWork_result`: forgetting the charge gives exactly the production
result, accepted stream or refusal, for every source. `Concrete.LexWorkBound` bounds the charge.

**One unit** is one list or array cell visited or built in one pass of the scanner's definition, one
byte moved by a primitive of the runtime (`String.ofList`, `String.toUTF8`, `ByteArray.extract`, a
conversion between an array and a list), or one test of a function that neither loops nor recurses.
A function of the last kind carries a numeral: the number of cells it can look at
(`decodeStepWork`, `decodeSuffixWork`, `byteLiteralWork`). Everything that recurses over the source
or over a table is charged inside its recursion, so a scanner that reads a cell twice pays twice:
`rescanSpell` is the string arm before ISS-0200 and pays for both walks to the end of the file.

**What the compiled code does differently.** Where the definition is not tail recursive, the
compiler runs a loop with an accumulator (`@[csimp]`: `scanIdentBody`, `stringBody`, and the
toolchain's `List.map`, `List.append`, `List.splitAt`, `List.take`, `List.foldr`), which visits each built cell
once more to reverse it: at most one more visit for each cell charged here. Arithmetic on `Nat` is
one unit whatever the width of the number. The numbers here are byte offsets, lines and columns, and
the value of an integer token, which has at most `integerDigitLimit` digits. Reference counting and
allocation are not counted. That the charges cover the compiled code's work is a reading of the
definitions, not a theorem.
-/

namespace Concrete.Lex
open ConcreteSpec ConcreteSpec.Surface0

/-! ## Projections of a charged computation -/

section WorkLemmas
variable {α β : Type}

theorem work_bind_result (a : WorkM α) (f : α → WorkM β) : (a >>= f).result = (f a.result).result := rfl
theorem work_bind_cost (a : WorkM α) (f : α → WorkM β) :
    (a >>= f).cost = a.cost + (f a.result).cost := rfl
theorem work_pure_result (a : α) : (pure a : WorkM α).result = a := rfl
theorem work_pure_cost (a : α) : (pure a : WorkM α).cost = 0 := rfl

end WorkLemmas

/-! ## List passes, one unit for each cell -/

section ListPasses
variable {α β : Type}

def lengthWork : List α → WorkM Nat
  | [] => pure 0
  | _ :: rest => do
    WorkM.charge 1
    return (← lengthWork rest) + 1

def mapWork (f : α → β) : List α → WorkM (List β)
  | [] => pure []
  | a :: rest => do
    WorkM.charge 1
    return f a :: (← mapWork f rest)

/-- `List.map` of a function that has work of its own. -/
def mapMeasured (f : α → WorkM β) : List α → WorkM (List β)
  | [] => pure []
  | a :: rest => do
    WorkM.charge 1
    let b ← f a
    return b :: (← mapMeasured f rest)

def foldlWork (f : β → α → β) : β → List α → WorkM β
  | acc, [] => pure acc
  | acc, a :: rest => do
    WorkM.charge 1
    foldlWork f (f acc a) rest

def appendWork : List α → List α → WorkM (List α)
  | [], tail => pure tail
  | a :: rest, tail => do
    WorkM.charge 1
    return a :: (← appendWork rest tail)

def splitAtWork : Nat → List α → WorkM (List α × List α)
  | 0, input => pure ([], input)
  | _ + 1, [] => pure ([], [])
  | n + 1, a :: rest => do
    WorkM.charge 1
    let (before, after) ← splitAtWork n rest
    return (a :: before, after)

/-- Push every cell onto an array, as `List.toArray` does. -/
def pushWork : List α → Array α → WorkM (Array α)
  | [], acc => pure acc
  | a :: rest, acc => do
    WorkM.charge 1
    pushWork rest (acc.push a)

def toArrayWork (cells : List α) : WorkM (Array α) := pushWork cells #[]

/-- The primitive that turns an array into a list moves every cell once. -/
def toListWork (cells : Array α) : WorkM (List α) := do
  WorkM.charge cells.size
  return cells.toList

@[simp] theorem lengthWork_result (cells : List α) : (lengthWork cells).result = cells.length := by
  induction cells with
  | nil => rfl
  | cons _ _ ih => simp [lengthWork, work_bind_result, work_pure_result, ih]

@[simp] theorem mapWork_result (f : α → β) (cells : List α) :
    (mapWork f cells).result = cells.map f := by
  induction cells with
  | nil => rfl
  | cons _ _ ih => simp [mapWork, work_bind_result, work_pure_result, ih]

@[simp] theorem mapMeasured_result (f : α → WorkM β) (cells : List α) :
    (mapMeasured f cells).result = cells.map fun a => (f a).result := by
  induction cells with
  | nil => rfl
  | cons _ _ ih => simp [mapMeasured, work_bind_result, work_pure_result, ih]

@[simp] theorem foldlWork_result (f : β → α → β) (acc : β) (cells : List α) :
    (foldlWork f acc cells).result = cells.foldl f acc := by
  induction cells generalizing acc with
  | nil => rfl
  | cons _ _ ih => simp [foldlWork, work_bind_result, ih]

@[simp] theorem appendWork_result (front tail : List α) :
    (appendWork front tail).result = front ++ tail := by
  induction front with
  | nil => rfl
  | cons _ _ ih => simp [appendWork, work_bind_result, work_pure_result, ih]

@[simp] theorem splitAtWork_result (n : Nat) (cells : List α) :
    (splitAtWork n cells).result = cells.splitAt n := by
  induction cells generalizing n with
  | nil => cases n <;> simp [splitAtWork, work_pure_result]
  | cons _ _ ih =>
    cases n with
    | zero => simp [splitAtWork, work_pure_result]
    | succ n => simp [splitAtWork, work_bind_result, work_pure_result, ih]

theorem pushWork_result (cells : List α) (acc : Array α) :
    (pushWork cells acc).result = acc ++ cells.toArray := by
  induction cells generalizing acc with
  | nil => simp [pushWork, work_pure_result]
  | cons _ _ ih => simp [pushWork, work_bind_result, ih]

@[simp] theorem toArrayWork_result (cells : List α) : (toArrayWork cells).result = cells.toArray := by
  simp [toArrayWork, pushWork_result]

@[simp] theorem toListWork_result (cells : Array α) : (toListWork cells).result = cells.toList := rfl

end ListPasses

/-! ## Decoding -/

/-- `decodeStep` looks at no more than four bytes and builds a chunk of no more than four. -/
def decodeStepWork (off : Nat) (input : List UInt8) : WorkM (Except DecodeError (ScalarStep input)) := do
  WorkM.charge 8
  return decodeStep off input

def decodeFuelWork (source : Bool) :
    Nat → Nat → List UInt8 → List Nat → WorkM (Except DecodeError (List Nat))
  | _, _, [], acc => do return .ok (← WorkM.reverse acc)
  | 0, off, _ :: _, _ => pure (.error ⟨off, .truncated⟩)
  | fuel + 1, off, a :: bs, acc => do
    match ← decodeStepWork off (a :: bs) with
    | .error e => return .error e
    | .ok s =>
      if source && s.value == 0 then return .error ⟨off, .nul⟩
      else if source && s.value == 0xFEFF then return .error ⟨off, .bom⟩
      else do
        let width ← lengthWork s.chunk
        decodeFuelWork source fuel (off + width) s.rest (s.value :: acc)

def checkSourceWork (bytes : List UInt8) : WorkM (Except DecodeError (List Nat)) := do
  let fuel ← lengthWork bytes
  decodeFuelWork true fuel 0 bytes []

theorem decodeFuelWork_result (source : Bool) (fuel off : Nat) (input : List UInt8) (acc : List Nat) :
    (decodeFuelWork source fuel off input acc).result = decodeFuel source fuel off input acc := by
  induction fuel generalizing off input acc with
  | zero => cases input <;> simp [decodeFuelWork, decodeFuel, work_bind_result, work_pure_result]
  | succ fuel ih =>
    cases input with
    | nil => simp [decodeFuelWork, decodeFuel, work_bind_result, work_pure_result]
    | cons a bs =>
      simp only [decodeFuelWork, decodeFuel, work_bind_result, decodeStepWork, work_pure_result]
      cases decodeStep off (a :: bs) with
      | error => rfl
      | ok s =>
        dsimp only
        split
        · rfl
        · split
          · rfl
          · simp only [work_bind_result, lengthWork_result, ih]

@[simp] theorem checkSourceWork_result (bytes : List UInt8) :
    (checkSourceWork bytes).result = checkSource bytes := by
  simp [checkSourceWork, work_bind_result, decodeFuelWork_result, checkSource, sourceAt, decodeLoop]

/-! ## Token classes -/

def scanIdentBodyWork : List Nat → WorkM (List Nat × List Nat)
  | [] => pure ([], [])
  | c :: cs => do
    WorkM.charge 1
    if IdentContinue c then
      let (body, rest) ← scanIdentBodyWork cs
      return (c :: body, rest)
    else return ([], c :: cs)

@[simp] theorem scanIdentBodyWork_result (cs : List Nat) :
    (scanIdentBodyWork cs).result = scanIdentBody cs := by
  induction cs with
  | nil => rfl
  | cons c cs ih =>
    simp only [scanIdentBodyWork, scanIdentBody, work_bind_result]
    split
    · simp only [work_bind_result, ih, work_pure_result]
    · rfl

def identifierWork : List Nat → WorkM (Option (List Nat × List Nat))
  | [] => pure none
  | c :: cs => do
    WorkM.charge 1
    if IdentStart c then
      let (body, rest) ← scanIdentBodyWork cs
      return some (c :: body, rest)
    else return none

@[simp] theorem identifierWork_result (cs : List Nat) :
    (identifierWork cs).result = identifier cs := by
  cases cs with
  | nil => rfl
  | cons c cs =>
    simp only [identifierWork, identifier, work_bind_result]
    split
    · simp only [work_bind_result, scanIdentBodyWork_result, work_pure_result]
    · rfl

/-- The bytes `String.ofList` writes, scalar by scalar. -/
def writeWork : List Char → WorkM Unit
  | [] => pure ()
  | c :: cs => do
    WorkM.charge c.utf8Size
    writeWork cs

def scalarTextWork (cs : List Nat) : WorkM String := do
  let chars ← mapWork Char.ofNat cs
  writeWork chars
  return String.ofList chars

@[simp] theorem scalarTextWork_result (cs : List Nat) : (scalarTextWork cs).result = scalarText cs := by
  simp [scalarTextWork, work_bind_result, work_pure_result, scalarText]

/-- Look a spelling up in a table, paying for each entry visited and its bytes compared. -/
def lookupWork {α : Type} (name : String) : List (String × α) → WorkM (Option (String × α))
  | [] => pure none
  | entry :: rest => do
    WorkM.charge (1 + entry.1.utf8ByteSize)
    if entry.1 == name then return some entry else lookupWork name rest

@[simp] theorem lookupWork_result {α : Type} (name : String) (table : List (String × α)) :
    (lookupWork name table).result = table.find? fun entry => entry.1 == name := by
  induction table with
  | nil => rfl
  | cons entry rest ih =>
    simp only [lookupWork, List.find?_cons, work_bind_result]
    cases entry.1 == name <;> simp [ih, work_pure_result]

def wordValueWork (name : String) : WorkM TokenValue := do
  let ⟨found, same⟩ ← (lookupWork name wordTokens).attach
  return match found, same with
  | none, _ => .name name
  | some entry, same => .fixed entry.2 ((show ∀ e ∈ wordTokens, e.2.IsFixed by decide)
      entry (List.mem_of_find?_eq_some ((lookupWork_result name wordTokens).symm.trans same)))

@[simp] theorem wordValueWork_result (name : String) : (wordValueWork name).result = wordValue name := by
  simp only [wordValueWork, work_bind_result, WorkM.attach, work_pure_result]
  unfold wordValue
  split <;> split <;> simp_all

def boundedDigitsWork (radix : Radix) : Nat → List Nat → WorkM (Option (List Nat × List Nat))
  | _, [] => pure (some ([], []))
  | budget, c :: cs => do
    WorkM.charge 1
    if BaseDigit radix c then
      match budget with
      | 0 => return none
      | budget + 1 =>
        return (← boundedDigitsWork radix budget cs).map fun (digits, rest) => (c :: digits, rest)
    else return some ([], c :: cs)

@[simp] theorem boundedDigitsWork_result (radix : Radix) (budget : Nat) (input : List Nat) :
    (boundedDigitsWork radix budget input).result = boundedDigits radix budget input := by
  induction input generalizing budget with
  | nil => cases budget <;> rfl
  | cons c cs ih =>
    cases budget with
    | zero =>
      simp only [boundedDigitsWork, boundedDigits, work_bind_result]
      split <;> rfl
    | succ budget =>
      simp only [boundedDigitsWork, boundedDigits, work_bind_result]
      split
      · simp only [work_bind_result, work_pure_result, ih]
      · rfl

/-- Nine comparisons with a constant of at most three scalars: no more than four cells each. -/
def decodeSuffixWork (suffix : List Nat) : WorkM (Option (Option ConcreteSpec.IntTy)) := do
  WorkM.charge 36
  return decodeSuffix suffix

def positionalValueWork (radix : Radix) (digits : List Nat) : WorkM Nat :=
  foldlWork (fun value c => value * radix.base +
    (if 97 ≤ c ∧ c ≤ 102 then c - 97 + 10 else c - 48)) 0 digits

@[simp] theorem positionalValueWork_result (radix : Radix) (digits : List Nat) :
    (positionalValueWork radix digits).result = positionalValue radix digits := by
  simp [positionalValueWork, positionalValue]

def finishIntegerDigitsWork (radix : Radix) (digitOut : List Nat × List Nat) :
    WorkM (Except IntegerError (Option IntegerToken)) := do
  let suffixOut ← scanIdentBodyWork digitOut.2
  match digitOut.1 with
  | [] => return if radix = .decimal then .ok none else .error (.missingDigits radix)
  | digits => do
    WorkM.charge 2
    if DigitsAccepted radix digits then
      match ← decodeSuffixWork suffixOut.1 with
      | some typeSuffix =>
        let value ← positionalValueWork radix digits
        let front ← appendWork radix.basePrefix digits
        let lexeme ← appendWork front suffixOut.1
        return .ok (some ⟨lexeme, value, typeSuffix, suffixOut.2⟩)
      | none => return .error (.invalidSuffix suffixOut.1)
    else return .error .leadingZero

@[simp] theorem finishIntegerDigitsWork_result (radix : Radix) (digitOut : List Nat × List Nat) :
    (finishIntegerDigitsWork radix digitOut).result = finishIntegerDigits radix digitOut := by
  obtain ⟨digits, rest⟩ := digitOut
  simp only [finishIntegerDigitsWork, finishIntegerDigits, work_bind_result, scanIdentBodyWork_result]
  cases digits with
  | nil => rfl
  | cons c cs =>
    simp only [work_bind_result]
    split
    · simp only [work_bind_result, decodeSuffixWork, work_pure_result]
      cases decodeSuffix (scanIdentBody rest).1 with
      | none => rfl
      | some typeSuffix =>
        simp only [work_bind_result, work_pure_result, positionalValueWork_result, appendWork_result]
    · rfl

def prefixRestWork : List Nat → List Nat → WorkM (Option (List Nat))
  | [], input => pure (some input)
  | _ :: _, [] => do WorkM.charge 1; return none
  | a :: token, b :: input => do
    WorkM.charge 1
    if a = b then prefixRestWork token input else return none

@[simp] theorem prefixRestWork_result (token input : List Nat) :
    (prefixRestWork token input).result = prefixRest token input := by
  induction token generalizing input with
  | nil => cases input <;> rfl
  | cons a token ih =>
    cases input with
    | nil => rfl
    | cons b input =>
      simp only [prefixRestWork, prefixRest, work_bind_result]
      split
      · exact ih input
      · rfl

def longestMatchAuxWork (input : List Nat) : List (List Nat) → WorkM (Option (List Nat × List Nat))
  | [] => pure none
  | token :: table => do
    WorkM.charge 1
    match ← prefixRestWork token input with
    | none => longestMatchAuxWork input table
    | some rest =>
      if token = [] then longestMatchAuxWork input table
      else
        match ← longestMatchAuxWork input table with
        | none => return some (token, rest)
        | some (other, otherRest) =>
          let width ← lengthWork other
          let mine ← lengthWork token
          return if width < mine then some (token, rest) else some (other, otherRest)

@[simp] theorem longestMatchAuxWork_result (input : List Nat) (table : List (List Nat)) :
    (longestMatchAuxWork input table).result = longestMatchAux input table := by
  induction table with
  | nil => rfl
  | cons token table ih =>
    simp only [longestMatchAuxWork, longestMatchAux, work_bind_result, prefixRestWork_result]
    cases prefixRest token input with
    | none => exact ih
    | some rest =>
      dsimp only
      split
      · exact ih
      · simp only [work_bind_result, ih]
        cases longestMatchAux input table with
        | none => rfl
        | some pair => simp [work_bind_result, work_pure_result]

/-- `punctuationToken`: the longest match, then the spelling's text looked up in the catalog,
whose entries are first paired with their membership. -/
def punctuationTokenWork (input : List Nat) : WorkM (Option (TokenValue × List Nat × List Nat)) := do
  match ← longestMatchAuxWork input punctuationScalars with
  | none => return none
  | some (lexeme, rest) =>
    let text ← scalarTextWork lexeme
    WorkM.charge punctuation.length
    let _ ← lookupWork text punctuation
    return do
      let entry ← punctuation.attach.find? fun e => e.val.1 == text
      return (.fixed entry.val.2 (punctuation_fixed entry.property), lexeme, rest)

@[simp] theorem punctuationTokenWork_result (input : List Nat) :
    (punctuationTokenWork input).result = punctuationToken input := by
  simp only [punctuationTokenWork, punctuationToken, longestMatch, work_bind_result,
    longestMatchAuxWork_result]
  cases longestMatchAux input punctuationScalars with
  | none => rfl
  | some pair => simp [work_bind_result, work_pure_result]

def stringPrependWork (raw : List Nat) (c : Nat)
    (scanned : Except (StringError × Nat) (List Nat × List Nat × List Nat)) :
    WorkM (Except (StringError × Nat) (List Nat × List Nat × List Nat)) := do
  WorkM.charge (2 * raw.length)
  return stringPrepend raw c scanned

def stringBodyWork : List Nat → WorkM (Except (StringError × Nat) (List Nat × List Nat × List Nat))
  | [] => do WorkM.charge 1; return .error (.unterminated, 0)
  | 34 :: rest => do WorkM.charge 1; return .ok ([34], [], rest)
  | 92 :: escaped :: input => do
    WorkM.charge 2
    match decodeEscape escaped with
    | some decoded => stringPrependWork [92, escaped] decoded (← stringBodyWork input)
    | none => return .error (.invalidEscape escaped, 1)
  | 92 :: [] => do WorkM.charge 2; return .error (.unterminated, 1)
  | c :: input => do
    WorkM.charge 1
    if ForbiddenRaw c then return .error (.rawForbidden c, 0)
    else stringPrependWork [c] c (← stringBodyWork input)

@[simp] theorem stringBodyWork_result (cs : List Nat) :
    (stringBodyWork cs).result = stringBody cs := by
  induction cs using stringBody.induct with
  | case1 | case2 | case5 => rfl
  | case3 escaped input decoded found ih =>
    simp only [stringBodyWork, stringBody, found, work_bind_result, stringPrependWork, work_pure_result, ih]
  | case4 escaped input absent =>
    simp only [stringBodyWork, stringBody, absent, work_bind_result, work_pure_result]
  | case6 c input notQuote notEscape notEnd raw =>
    have unfolded : stringBodyWork (c :: input) =
        (do WorkM.charge 1; return .error (.rawForbidden c, 0)) := by
      cases input <;> simp [stringBodyWork, raw]
    rw [unfolded]
    cases input <;> simp [stringBody, raw, work_bind_result, work_pure_result]
  | case7 c input notQuote notEscape notEnd raw ih =>
    have unfolded : stringBodyWork (c :: input) =
        (do WorkM.charge 1; stringPrependWork [c] c (← stringBodyWork input)) := by
      cases input <;> simp [stringBodyWork, raw]
    rw [unfolded]
    cases input <;> simp_all [stringBody, work_bind_result, work_pure_result, stringPrependWork]

/-- `byteLiteral` looks at no more than four scalars and six escapes, and builds at most four cells. -/
def byteLiteralWork (cs : List Nat) : WorkM (Except ByteError (Option (List Nat × Nat × List Nat))) := do
  WorkM.charge 14
  return byteLiteral cs

def labelWork : List Nat → WorkM (Option (List Nat × List Nat))
  | 39 :: input => do
    WorkM.charge 1
    match ← identifierWork input with
    | some (name, rest) => return some (39 :: name, rest)
    | none => return none
  | _ => pure none

@[simp] theorem labelWork_result (cs : List Nat) : (labelWork cs).result = label cs := by
  unfold labelWork
  split
  · simp only [work_bind_result, identifierWork_result, label]
    cases identifier _ <;> rfl
  · rename_i other
    unfold label
    split
    · exact (other _ rfl).elim
    · rfl

/-! ## Refusals -/

def literalFailureWork (fileId : ConcreteSpec.Core.FileId) (pos : Position) (input : List Nat)
    (offset width : Nat) (issue : ConcreteSpec.StageInterface.LexIssue) : WorkM Refusal := do
  let (before, rest) ← splitAtWork offset input
  let start ← foldlWork Position.advance pos before
  let (cited, _) ← splitAtWork width rest
  let stop ← foldlWork Position.advance start cited
  return .source (.lexical issue (start.span stop fileId))

@[simp] theorem literalFailureWork_result (fileId : ConcreteSpec.Core.FileId) (pos : Position)
    (input : List Nat) (offset width : Nat) (issue : ConcreteSpec.StageInterface.LexIssue) :
    (literalFailureWork fileId pos input offset width issue).result =
      literalFailure fileId pos input offset width issue := by
  simp [literalFailureWork, literalFailure, work_bind_result, work_pure_result]

def integerFailureWork (fileId : ConcreteSpec.Core.FileId) (pos : Position) (input : List Nat)
    (radix : Radix) (digits : List Nat) (reason : IntegerError) : WorkM Refusal := do
  let (offset, width) ← (match reason with
    | .missingDigits _ => pure (radix.basePrefix.length, 1)
    | .leadingZero => pure (1, 1)
    | .invalidSuffix suffix =>
      lengthWork digits >>= fun read => lengthWork suffix >>= fun cited =>
        pure (radix.basePrefix.length + read, cited) : WorkM (Nat × Nat))
  literalFailureWork fileId pos input offset width (.integer reason)

@[simp] theorem integerFailureWork_result (fileId : ConcreteSpec.Core.FileId) (pos : Position)
    (input : List Nat) (radix : Radix) (digits : List Nat) (reason : IntegerError) :
    (integerFailureWork fileId pos input radix digits reason).result =
      integerFailure fileId pos input radix digits reason := by
  cases reason <;> simp [integerFailureWork, integerFailure, work_bind_result, work_pure_result]

def digitRunFailureWork (fileId : ConcreteSpec.Core.FileId) (pos : Position) (input : List Nat)
    (radix : Radix) (digitInput : List Nat) (limit : Nat) : WorkM Refusal := do
  WorkM.charge 4
  if 1 < limit ∧ ¬ DigitsAccepted radix (digitInput.take 2) then
    integerFailureWork fileId pos input radix [] .leadingZero
  else literalFailureWork fileId pos input (radix.basePrefix.length + limit) 1 (.digitLimit limit)

@[simp] theorem digitRunFailureWork_result (fileId : ConcreteSpec.Core.FileId) (pos : Position)
    (input : List Nat) (radix : Radix) (digitInput : List Nat) (limit : Nat) :
    (digitRunFailureWork fileId pos input radix digitInput limit).result =
      digitRunFailure fileId pos input radix digitInput limit := by
  simp only [digitRunFailureWork, digitRunFailure, work_bind_result]
  split <;> simp

def byteFailureWork (fileId : ConcreteSpec.Core.FileId) (pos : Position) (input : List Nat)
    (reason : ByteError) : WorkM Refusal :=
  let offset := match reason with
    | .invalidRaw _ => 1
    | .invalidEscape _ => 2
    | .unterminated => 3
  literalFailureWork fileId pos input offset 1 (.byte reason)

@[simp] theorem byteFailureWork_result (fileId : ConcreteSpec.Core.FileId) (pos : Position)
    (input : List Nat) (reason : ByteError) :
    (byteFailureWork fileId pos input reason).result = byteFailure fileId pos input reason := by
  cases reason <;> simp [byteFailureWork, byteFailure]

def unrecognizedTokenWork (fileId : ConcreteSpec.Core.FileId) (pos : Position) (input : List Nat) :
    WorkM Refusal :=
  match input with
  | 39 :: c :: _ => do
    WorkM.charge 2
    if ByteRaw c then literalFailureWork fileId pos input 2 1 (.byte .unterminated)
    else byteFailureWork fileId pos input (.invalidRaw c)
  | [39] => literalFailureWork fileId pos input 1 1 (.byte .unterminated)
  | _ => do WorkM.charge 2; return lexFailure fileId pos input .character

@[simp] theorem unrecognizedTokenWork_result (fileId : ConcreteSpec.Core.FileId) (pos : Position)
    (input : List Nat) :
    (unrecognizedTokenWork fileId pos input).result = unrecognizedToken fileId pos input := by
  unfold unrecognizedTokenWork
  split
  · simp only [work_bind_result, unrecognizedToken]
    split <;> simp
  · simp [unrecognizedToken]
  · rename_i pair single
    unfold unrecognizedToken
    split
    · exact (pair _ _ rfl).elim
    · exact (single rfl).elim
    · rfl

/-! ## Tokens -/

/-- How the string arm finds a literal's spelling from the input at its opening quote, the scalars
the string scanner consumed and the rest. -/
abbrev StringSpelling := List Nat → List Nat → List Nat → WorkM (List Nat)

/-- The production arm: the scanner has already built the spelling. -/
def consumedSpell : StringSpelling := fun _ taken _ => do
  WorkM.charge 1
  return 34 :: taken

/-- The string arm before ISS-0200: two walks to the end of the file for each literal. -/
def rescanSpell : StringSpelling := fun input _ rest => do
  let whole ← lengthWork input
  let left ← lengthWork rest
  return (← splitAtWork (whole - left) input).1

def nextTokenWork (spell : StringSpelling) (fileId : ConcreteSpec.Core.FileId) (input : List Nat)
    (pos : Position) : WorkM (Except Refusal (LosslessValue × List Nat × List Nat)) := do
  match ← identifierWork input with
  | some (name, rest) =>
    let text ← scalarTextWork name
    let value ← wordValueWork text
    return .ok (.parsed value, name, rest)
  | none =>
  WorkM.charge 2
  let (radix, digitInput) := splitRadix input
  match ← boundedDigitsWork radix integerDigitLimit digitInput with
  | none => return .error (← digitRunFailureWork fileId pos input radix digitInput integerDigitLimit)
  | some digits =>
  match ← finishIntegerDigitsWork radix digits with
  | .ok (some i) => return .ok (.parsed (.integer i.value radix i.suffix), i.lexeme, i.rest)
  | .error reason => return .error (← integerFailureWork fileId pos input radix digits.1 reason)
  | .ok none =>
  match ← punctuationTokenWork input with
  | some (value, spelling, rest) => return .ok (.parsed value, spelling, rest)
  | none =>
  match input with
  | 34 :: cs =>
    match ← stringBodyWork cs with
    | .ok (taken, decoded, rest) =>
      let text ← scalarTextWork decoded
      let spelling ← spell input taken rest
      return .ok (.stringLiteral text, spelling, rest)
    | .error reason => return .error (← literalFailureWork fileId pos input (1 + reason.2) 1 (.string reason.1))
  | _ =>
  match ← byteLiteralWork input with
  | .error reason => return .error (← byteFailureWork fileId pos input reason)
  | .ok (some (lexeme, decoded, rest)) => return .ok (.byteLiteral (UInt8.ofNat decoded), lexeme, rest)
  | .ok none =>
  match ← labelWork input with
  | some (lexeme, rest) =>
    let name ← scalarTextWork lexeme.tail
    return .ok (.label name, lexeme, rest)
  | none => return .error (← unrecognizedTokenWork fileId pos input)

/-- A spelling rule that gives what the production arm gives on every scanned literal. -/
def StringSpelling.Exact (spell : StringSpelling) : Prop :=
  ∀ cs taken decoded rest, stringBody cs = .ok (taken, decoded, rest) →
    (spell (34 :: cs) taken rest).result = 34 :: taken

theorem consumedSpell_exact : StringSpelling.Exact consumedSpell := fun _ _ _ _ _ => rfl

theorem rescanSpell_exact : StringSpelling.Exact rescanSpell := by
  intro cs taken decoded rest scanned
  simp only [rescanSpell, work_bind_result, work_pure_result, lengthWork_result, splitAtWork_result,
    List.splitAt_eq]
  exact stringBody_spelling scanned

theorem nextTokenWork_result {spell : StringSpelling} (exact' : spell.Exact)
    (fileId : ConcreteSpec.Core.FileId) (input : List Nat) (pos : Position) :
    (nextTokenWork spell fileId input pos).result = nextToken fileId input pos := by
  unfold nextTokenWork nextToken
  simp only [work_bind_result, identifierWork_result]
  cases identifier input with
  | some pair =>
    simp only [work_bind_result, work_pure_result, scalarTextWork_result, wordValueWork_result]
    rfl
  | none =>
    simp only [work_bind_result, boundedDigitsWork_result]
    cases boundedDigits (splitRadix input).1 integerDigitLimit (splitRadix input).2 with
    | none => exact congrArg Except.error (digitRunFailureWork_result ..)
    | some digits =>
      simp only [work_bind_result, finishIntegerDigitsWork_result]
      cases finishIntegerDigits (splitRadix input).1 digits with
      | error reason => exact congrArg Except.error (integerFailureWork_result ..)
      | ok found =>
        cases found with
        | some i => rfl
        | none =>
          simp only [work_bind_result, punctuationTokenWork_result, punct]
          cases punctuationToken input with
          | some triple => rfl
          | none =>
            simp only [Option.map]
            split
            · rename_i cs
              simp only [work_bind_result, stringBodyWork_result]
              cases scanned : stringBody cs with
              | ok triple =>
                obtain ⟨taken, decoded, rest⟩ := triple
                simp only [work_bind_result, work_pure_result, scalarTextWork_result,
                  exact' _ _ _ _ scanned]
                rfl
              | error reason => exact congrArg Except.error (literalFailureWork_result ..)
            · simp only [work_bind_result, byteLiteralWork, work_pure_result]
              cases byteLiteral input with
              | error => exact congrArg Except.error (byteFailureWork_result ..)
              | ok found =>
                cases found with
                | some triple => rfl
                | none =>
                  simp only [work_bind_result, labelWork_result]
                  cases label input with
                  | some pair =>
                    simp only [work_bind_result, work_pure_result, scalarTextWork_result]
                    rfl
                  | none => exact congrArg Except.error (unrecognizedTokenWork_result ..)

def tokensWork (spell : StringSpelling) (fileId : ConcreteSpec.Core.FileId) :
    Nat → List Nat → Position → Bool → List Piece → WorkM (Except Refusal (List Piece))
  | _, [], _, _, acc => do return .ok (← WorkM.reverse acc)
  | 0, _ :: _, _, _, _ => pure (.error (.internal "lexer exhausted its progress bound"))
  | fuel + 1, c :: cs, pos, comment, acc => do
    WorkM.charge 4
    if comment && c != 10 && c != 13 then
      if decide (CommentRaw c) then
        let stop := pos.advance c
        tokensWork spell fileId fuel cs stop true (extendComment fileId pos stop acc)
      else return .error (lexFailure fileId pos (c :: cs) .comment)
    else if whitespace? c then
      let stop := pos.advance c
      tokensWork spell fileId fuel cs stop false (recordSpace fileId pos stop acc)
    else
      match c :: cs with
      | 47 :: 47 :: rest =>
        let stop := (pos.advance 47).advance 47
        tokensWork spell fileId fuel rest stop true (.lineComment (pos.span stop fileId) :: acc)
      | input => do
        match ← nextTokenWork spell fileId input pos with
        | .error refusal => return .error refusal
        | .ok (value, lexeme, rest) =>
          let stop ← foldlWork Position.advance pos lexeme
          tokensWork spell fileId fuel rest stop false (.token value (pos.span stop fileId) :: acc)

theorem tokensWork_result {spell : StringSpelling} (exact' : spell.Exact)
    (fileId : ConcreteSpec.Core.FileId) (fuel : Nat) (input : List Nat) (pos : Position)
    (comment : Bool) (acc : List Piece) :
    (tokensWork spell fileId fuel input pos comment acc).result =
      tokens fileId fuel input pos comment acc := by
  induction fuel generalizing input pos comment acc with
  | zero => cases input <;> simp [tokensWork, tokens, work_bind_result, work_pure_result]
  | succ fuel ih =>
    cases input with
    | nil => simp [tokensWork, tokens, work_bind_result, work_pure_result]
    | cons c cs =>
      simp only [tokensWork, tokens, work_bind_result]
      split
      · split
        · exact ih ..
        · rfl
      · split
        · exact ih ..
        · split
          · rename_i same
            cases same
            exact ih ..
          · simp only [work_bind_result, nextTokenWork_result exact']
            cases nextToken fileId (c :: cs) pos with
            | error => rfl
            | ok triple =>
              obtain ⟨value, lexeme, rest⟩ := triple
              simp only [work_bind_result, foldlWork_result, ih]
              rfl

def encodingFailureWork (src : ByteArray) (fileId : ConcreteSpec.Core.FileId) (error : DecodeError) :
    WorkM Refusal := do
  let bytes ← toListWork src.data
  let (before, after) ← splitAtWork error.offset bytes
  let pos ← foldlWork (fun (p : Position) (b : UInt8) => p.advanceByte b.toNat) {} before
  let (cited, _) ← splitAtWork (encodingWidth error.reason) after
  let stop ← foldlWork (fun (p : Position) (b : UInt8) => p.advanceByte b.toNat) pos cited
  return .source (.lexical (.encoding error.reason) (pos.span stop fileId))

@[simp] theorem encodingFailureWork_result (src : ByteArray) (fileId : ConcreteSpec.Core.FileId)
    (error : DecodeError) :
    (encodingFailureWork src fileId error).result = encodingFailure src fileId error := by
  simp [encodingFailureWork, encodingFailure, work_bind_result, work_pure_result]

/-- `lexLossless` with its charge. A failed decode converts the source to a list again. -/
def lexLosslessWork (spell : StringSpelling) (exact' : spell.Exact) (src : ByteArray)
    (fileId : ConcreteSpec.Core.FileId) : WorkM (Except Refusal LosslessStream) := do
  let ⟨bytes, listed⟩ ← (toListWork src.data).attach
  match ← (checkSourceWork bytes).attach with
  | ⟨.error e, _⟩ => return .error (← encodingFailureWork src fileId e)
  | ⟨.ok cs, decoded⟩ =>
    let ⟨fuel, counted⟩ ← (lengthWork cs).attach
    match ← (tokensWork spell fileId fuel cs {} false []).attach with
    | ⟨.error e, _⟩ => return .error e
    | ⟨.ok _, scanned⟩ => return .ok (.ofScan
        (by rw [← checkSourceWork_result]; exact listed ▸ decoded)
        (by rw [← tokensWork_result exact', ← lengthWork_result]; exact counted ▸ scanned))

@[simp] theorem lexLosslessWork_result {spell : StringSpelling} (exact' : spell.Exact) (src : ByteArray)
    (fileId : ConcreteSpec.Core.FileId) :
    (lexLosslessWork spell exact' src fileId).result = lexLossless src fileId := by
  simp only [lexLosslessWork, work_bind_result, WorkM.attach]
  unfold lexLossless
  split
  · rename_i e found decoded
    have decoded : checkSource src.data.toList = .error e := by
      rw [← checkSourceWork_result]; exact found
    split
    · rename_i e' decoded'
      cases decoded.symm.trans decoded'
      exact congrArg Except.error (encodingFailureWork_result ..)
    · rename_i decoded'
      cases decoded.symm.trans decoded'
  · rename_i cs found decoded
    have decoded : checkSource src.data.toList = .ok cs := by
      rw [← checkSourceWork_result]; exact found
    split
    · rename_i decoded'
      cases decoded.symm.trans decoded'
    · rename_i cs' decoded'
      cases decoded.symm.trans decoded'
      simp only [work_bind_result]
      split
      · rename_i e found _
        have scanned : tokens fileId cs.length cs {} false [] = .error e := by
          rw [← tokensWork_result exact', ← lengthWork_result]; exact found
        split
        · rename_i scanned'
          cases scanned.symm.trans scanned'
          rfl
        · rename_i scanned'
          cases scanned.symm.trans scanned'
      · rename_i pieces found _
        have scanned : tokens fileId cs.length cs {} false [] = .ok pieces := by
          rw [← tokensWork_result exact', ← lengthWork_result]; exact found
        split
        · rename_i scanned'
          cases scanned.symm.trans scanned'
        · rename_i scanned'
          cases scanned.symm.trans scanned'
          rfl

/-! ## The retained stream the parser reads -/

namespace Bridge
open ConcreteSpec.StageInterface (Source RetainedToken RawPiece)

/-- The bytes `retainPiece` moves for a piece: its slice of the source and, for a string literal,
its decoded text as bytes, copied once and then turned into a list. -/
def pieceBytes : Piece → Nat
  | .token (.stringLiteral text) span => (span.stop - span.start) + 2 * text.utf8ByteSize
  | piece => piece.span.stop - piece.span.start

/-- `retainPiece` neither loops nor recurses: its work is the copies `pieceBytes` counts. -/
def retainPieceWork (stream : LosslessStream) (piece : {p // p ∈ stream.pieces}) : WorkM RetainedPiece := do
  WorkM.charge (1 + pieceBytes piece.val)
  return retainPiece stream piece

def groupWork : List RetainedPiece → WorkM Runs
  | [] => pure ⟨[], []⟩
  | piece :: rest => do
    WorkM.charge 1
    return (← groupWork rest).prepend piece

@[simp] theorem groupWork_result (pieces : List RetainedPiece) : (groupWork pieces).result = group pieces := by
  induction pieces with
  | nil => rfl
  | cons piece rest ih => simp [groupWork, group, work_bind_result, work_pure_result, ih]

def Runs.streamWork (runs : Runs) (source : Source) : WorkM ConcreteSpec.StageInterface.TokenStream := do
  let tokens ← toArrayWork (← mapWork Prod.snd runs.entries)
  let before ← mapMeasured (fun entry => toArrayWork entry.1) runs.entries
  let last ← toArrayWork runs.trailing
  let trivia ← toArrayWork (← appendWork before [last])
  return ⟨source, tokens, trivia⟩

@[simp] theorem Runs.streamWork_result (runs : Runs) (source : Source) :
    (runs.streamWork source).result = runs.stream source := by
  simp [Runs.streamWork, Runs.stream, work_bind_result, work_pure_result, Function.comp_def]

/-- `retain` with its charge; pairing the pieces with their membership costs a cell each. -/
def retainWork (source : Source) (stream : LosslessStream) :
    WorkM ConcreteSpec.StageInterface.TokenStream := do
  let _ ← lengthWork stream.pieces
  let retained ← mapMeasured (retainPieceWork stream) stream.pieces.attach
  (← groupWork retained).streamWork source

@[simp] theorem retainWork_result (source : Source) (stream : LosslessStream) :
    (retainWork source stream).result = retain source stream := by
  simp [retainWork, retain, work_bind_result, retainPieceWork, work_pure_result]

end Bridge

/-- The registered lexer with its charge, from the project's file to the retained stream. The spelling
rule is a parameter so that the control can run the arm ISS-0200 removed. -/
def lexStreamWith (spell : StringSpelling) (exact' : spell.Exact)
    (source : ConcreteSpec.StageInterface.Source) :
    WorkM (Except Concrete.Interfaces.LexRefusal ConcreteSpec.StageInterface.TokenStream) := do
  WorkM.charge 1
  match source.project.fileAt source.entryFile with
  | none => return .error (.missingFile source.entryFile)
  | some file =>
    let listed ← mapWork UInt8.ofNat file.source.bytes
    let bytes ← toArrayWork listed
    match ← (lexLosslessWork spell exact' ⟨bytes⟩ source.entryFile).attach with
    | ⟨.ok stream, _⟩ => return .ok (← Bridge.retainWork source stream)
    | ⟨.error _, refused⟩ => return .error (stageRefusal
        (src := ⟨bytes⟩) (fileId := source.entryFile) ((lexLosslessWork_result ..).symm.trans refused))

/-- Forgetting the charge gives exactly the production lexer's result, accepted stream or refusal. -/
@[simp] theorem lexStreamWith_result {spell : StringSpelling} (exact' : spell.Exact)
    (source : ConcreteSpec.StageInterface.Source) :
    (lexStreamWith spell exact' source).result = lexStream source := by
  simp only [lexStreamWith, work_bind_result]
  unfold lexStream
  cases source.project.fileAt source.entryFile with
  | none => rfl
  | some file =>
    simp only [work_bind_result, WorkM.attach, mapWork_result, toArrayWork_result]
    split
    · rename_i stream found _
      have scanned : lexLossless ⟨(file.source.bytes.map UInt8.ofNat).toArray⟩ source.entryFile = .ok stream := by
        rw [← lexLosslessWork_result exact']; simpa only [toArrayWork_result] using found
      split
      · rename_i scanned'
        cases scanned.symm.trans scanned'
        exact congrArg Except.ok (Bridge.retainWork_result ..)
      · rename_i scanned'
        cases scanned.symm.trans scanned'
    · rename_i e found _
      have scanned : lexLossless ⟨(file.source.bytes.map UInt8.ofNat).toArray⟩ source.entryFile = .error e := by
        rw [← lexLosslessWork_result exact']; simpa only [toArrayWork_result] using found
      split
      · rename_i scanned'
        cases scanned.symm.trans scanned'
      · rename_i scanned'
        cases scanned.symm.trans scanned'
        rfl

/-- The charged production lexer. -/
def lexStreamWork : ConcreteSpec.StageInterface.Source →
    WorkM (Except Concrete.Interfaces.LexRefusal ConcreteSpec.StageInterface.TokenStream) :=
  lexStreamWith consumedSpell consumedSpell_exact

@[simp] theorem lexStreamWork_result (source : ConcreteSpec.StageInterface.Source) :
    (lexStreamWork source).result = lexStream source := lexStreamWith_result ..

end Concrete.Lex

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- this module realizes the equation lemmas of its definitions, once, so every importer shares one realization.
#guard_msgs (drop info) in #print axioms Concrete.Lex.Bridge.pieceBytes._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms Concrete.Lex.Bridge.pieceBytes._sparseCasesOn_2.else_eq
#guard_msgs (drop info) in #print axioms Concrete.Lex.Bridge.pieceBytes.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Lex.consumedSpell.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Lex.lexStreamWork.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Lex.toListWork.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Lex.writeWork.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Lex.writeWork.eq_def
