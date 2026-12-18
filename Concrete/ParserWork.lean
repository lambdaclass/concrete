import Concrete.Interfaces.Pipeline
import Concrete.SealedEquations.Interfaces.Pipeline
import ConcreteSpec.SealedEquations.StageGrammarCore
import ConcreteSpec.SealedEquations.StageInterface
import Concrete.LexWorkBound

/-!
# The registered parser, with a charge for the work it does

The registered parser (`parse`) reads the retained tokens into its view, checks every token's
coordinates against a table of each file's positions, and runs the LL(1) machine, which counts its own
steps. `parserStageWork` is that stage with a charge attached to each pass, and it is the code the
compiler runs for `parse` (`parse_eq_run`):

* the coordinate check's answer is the one the stage uses, and the end of the entry file comes from
  the check's own table, so the file is not walked again for it (`validateCoordinates_eof`);
* the machine runs once, and the stage takes its answer and its step count from that run;
* `parserStageWork_result`: the stage's result is the registered parser's, on every input;
* `parserStageWork_cost`: its charge is linear in the project's bytes and files and the tokens.

One unit is the same as in `Concrete.LexWork`. The machine's unit is its own: one production entered, one
right-hand side position visited, or one constructor of an action built (`Derives`, `Action.eval`); the
count is `ParseCursor.steps`, which the sealed machine keeps. `tokenLocation` and `machine` restate code
that the sealed files keep private or inside `ParserEngine.run`; `validateCoordinatesWork_result` and
`engineWork_eq` are what ties them to it.
-/

namespace Concrete.ParserWork
open ConcreteSpec ConcreteSpec.StageInterface ConcreteSpec.StageGrammar
open ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan
open Concrete.Lex (toListWork lengthWork work_bind_result work_bind_cost work_pure_result work_pure_cost
  toListWork_result toListWork_cost lengthWork_result lengthWork_cost)

/-! ## The coordinate check -/

@[inline] private def positionsStep :
    (s : List Nat × Position × Array (Nat × Nat)) → WorkM (WorkLoop.Next (·.1.length) s (Array (Nat × Nat)))
  | ([], pos, table) => do
    WorkM.charge 1
    return .inl (table.push (pos.line, pos.column))
  | (byte :: rest, pos, table) => do
    WorkM.charge 1
    return .inr ⟨(rest, pos.advanceByte byte, table.push (pos.line, pos.column)), Nat.lt_succ_self _⟩

private def positionsLoop (bytes : List Nat) (pos : Position) (table : Array (Nat × Nat)) :
    WorkM (Array (Nat × Nat)) :=
  WorkLoop.run _ positionsStep (bytes, pos, table)

/-- The line and column at each byte offset of a file, its end included. -/
def positionsWork (source : SourceText) : WorkM (Array (Nat × Nat)) := do
  let count ← lengthWork source.bytes
  positionsLoop source.bytes {} (Array.emptyWithCapacity (count + 1))

@[inline] private def tablesStep :
    (s : List File × Array (Array (Nat × Nat))) → WorkM (WorkLoop.Next (·.1.length) s (Array (Array (Nat × Nat))))
  | ([], tables) => pure (.inl tables)
  | (file :: rest, tables) => do
    WorkM.charge 1
    let table ← positionsWork file.source
    return .inr ⟨(rest, tables.push table), Nat.lt_succ_self _⟩

private def tablesLoop (files : List File) (tables : Array (Array (Nat × Nat))) :
    WorkM (Array (Array (Nat × Nat))) :=
  WorkLoop.run _ tablesStep (files, tables)

/-- One token's check: at most three table lookups and five comparisons. -/
def tokenLocation (files : Array (Array (Nat × Nat))) (span : FileSpan) : Option LocationRefusal :=
  match files[span.file.index]? with
  | none => some .unknownFile
  | some table =>
    if !(span.startOffset ≤ span.endOffset) then some .reversedRange
    else if !(span.endOffset < table.size) then some (.pastEnd (table.size - 1))
    else
      match table[span.startOffset]? with
      | none => some (.pastEnd (table.size - 1))
      | some (line, col) =>
        if span.line != line then some (.wrongLine line)
        else if span.col != col then some (.wrongColumn col)
        else none

/-- One token's check, eight units. -/
@[inline] private def tokensCheckStep (files : Array (Array (Nat × Nat))) :
    (s : List (Located TokenValue)) → WorkM (WorkLoop.Next (·.length) s (Option (FileSpan × LocationRefusal)))
  | [] => pure (.inl none)
  | token :: rest => do
    WorkM.charge 8
    match tokenLocation files token.span with
    | some reason => return .inl (some (token.span, reason))
    | none => return .inr ⟨rest, Nat.lt_succ_self _⟩

/-- The first token whose coordinates are wrong. -/
private def tokensCheck (files : Array (Array (Nat × Nat))) (tokens : List (Located TokenValue)) :
    WorkM (Option (FileSpan × LocationRefusal)) :=
  WorkLoop.run _ (tokensCheckStep files) tokens

/-- `ParserView.validateCoordinates` with its charge: one table for each file of the project, then one
check for each token up to the first that fails. -/
def validateCoordinatesWork (input : ParserView) :
    WorkM (Except (FileSpan × LocationRefusal) FileSpan) := do
  let entries ← toListWork input.source.project.entries
  let files ← tablesLoop entries (Array.emptyWithCapacity input.source.project.entries.size)
  WorkM.charge 2
  let entry := input.source.entryFile
  let missing : FileSpan := ⟨entry, 0, 0, 1, 1⟩
  match files[entry.index]? with
  | none => return .error (missing, .unknownFile)
  | some positions =>
    match positions.back? with
    | none => return .error (missing, .unknownFile)
    | some (line, col) =>
      let tokens ← toListWork input.tokens
      match ← tokensCheck files tokens with
      | some bad => return .error bad
      | none => return .ok ⟨entry, positions.size - 1, positions.size - 1, line, col⟩

/-- The table each file of the project gets. -/
private def positionTable (file : File) : Array (Nat × Nat) :=
  ((file.source.bytes.scanl Position.advanceByte {}).map fun pos => (pos.line, pos.column)).toArray

private theorem positionsLoop_eq (bytes : List Nat) (pos : Position) (table : Array (Nat × Nat)) :
    (positionsLoop bytes pos table).result =
        table ++ ((bytes.scanl Position.advanceByte pos).map fun pos => (pos.line, pos.column)).toArray ∧
      (positionsLoop bytes pos table).cost = bytes.length + 1 := by
  induction bytes generalizing pos table with
  | nil =>
    rw [positionsLoop, WorkLoop.run_eq]
    simp [positionsStep, work_bind_result, work_bind_cost, work_pure_result, work_pure_cost]
  | cons byte rest ih =>
    obtain ⟨same, cost⟩ := ih (pos.advanceByte byte) (table.push (pos.line, pos.column))
    unfold positionsLoop at *
    rw [WorkLoop.run_eq]
    simp only [positionsStep, work_bind_result, work_bind_cost, work_pure_result, work_pure_cost,
      WorkM.charge_cost, Sum.elim_inr, List.length_cons]
    exact ⟨by simp [same], by omega⟩

private theorem positionsWork_result (file : File) :
    (positionsWork file.source).result = positionTable file := by
  simp [positionsWork, work_bind_result, (positionsLoop_eq ..).1, positionTable]

private theorem positionsWork_cost (file : File) :
    (positionsWork file.source).cost = 2 * file.source.bytes.length + 1 := by
  simp only [positionsWork, work_bind_cost, lengthWork_cost, (positionsLoop_eq ..).2]
  omega

private theorem tablesLoop_eq (files : List File) (tables : Array (Array (Nat × Nat))) :
    (tablesLoop files tables).result = tables ++ (files.map positionTable).toArray ∧
      (tablesLoop files tables).cost = 2 * files.length + 2 * (files.map fun file => file.source.bytes.length).sum := by
  induction files generalizing tables with
  | nil =>
    rw [tablesLoop, WorkLoop.run_eq]
    simp [tablesStep, work_bind_result, work_bind_cost, work_pure_result, work_pure_cost]
  | cons file rest ih =>
    obtain ⟨same, cost⟩ := ih (tables.push (positionTable file))
    unfold tablesLoop at *
    rw [WorkLoop.run_eq]
    simp only [tablesStep, work_bind_result, work_bind_cost, work_pure_result, work_pure_cost, WorkM.charge_cost,
      positionsWork_result, positionsWork_cost, Sum.elim_inr, List.length_cons, List.map_cons, List.sum_cons]
    exact ⟨by simp [same], by omega⟩

private theorem tokensCheck_eq (files : Array (Array (Nat × Nat))) (tokens : List (Located TokenValue)) :
    (tokensCheck files tokens).result =
        tokens.findSome? (fun token => (tokenLocation files token.span).map fun reason => (token.span, reason)) ∧
      (tokensCheck files tokens).cost ≤ 8 * tokens.length := by
  induction tokens with
  | nil => exact ⟨(WorkLoop.run_stop rfl).1, Nat.le_of_eq (WorkLoop.run_stop rfl).2⟩
  | cons token rest ih =>
    obtain ⟨same, cost⟩ := ih
    unfold tokensCheck at *
    rw [WorkLoop.run_eq]
    simp only [tokensCheckStep, List.findSome?_cons, List.length_cons, work_bind_result, work_bind_cost,
      WorkM.charge_cost]
    cases tokenLocation files token.span with
    | none =>
      simp only [work_pure_result, work_pure_cost, Sum.elim_inr, Option.map_none]
      exact ⟨same, by omega⟩
    | some =>
      simp only [work_pure_result, work_pure_cost, Sum.elim_inl, Option.map_some]
      exact ⟨trivial, by omega⟩

/-- Forgetting the charge gives the sealed check's result on every view. -/
@[simp] theorem validateCoordinatesWork_result (input : ParserView) :
    (validateCoordinatesWork input).result = input.validateCoordinates := by
  simp only [validateCoordinatesWork, work_bind_result, toListWork_result, (tablesLoop_eq ..).1,
    Array.emptyWithCapacity_eq, Array.empty_append]
  symm
  unfold ParserView.validateCoordinates
  dsimp only
  split
  · rename_i positions found
    have found' : (input.source.project.entries.toList.map positionTable).toArray[input.source.entryFile.index]? =
      some positions := found
    simp only [found']
    split
    · rename_i line col last
      simp only [last, work_bind_result, toListWork_result, (tokensCheck_eq ..).1]
      split
      · rename_i bad first
        have first' : input.tokens.toList.findSome? (fun token =>
            (tokenLocation (input.source.project.entries.toList.map positionTable).toArray token.span).map
              fun reason => (token.span, reason)) = some bad := by
          rw [Array.findSome?_toList]; exact first
        simp only [first']
        rfl
      · rename_i clean
        have clean' : input.tokens.toList.findSome? (fun token =>
            (tokenLocation (input.source.project.entries.toList.map positionTable).toArray token.span).map
              fun reason => (token.span, reason)) = none := by
          rw [Array.findSome?_toList]; exact Option.eq_none_iff_forall_ne_some.mpr clean
        simp only [clean']
        rfl
    · rename_i last
      have empty : positions.back? = none :=
        Option.eq_none_iff_forall_ne_some.mpr fun place => last place.1 place.2
      simp only [empty]
      rfl
  · rename_i missing
    have missing' : (input.source.project.entries.toList.map positionTable).toArray[input.source.entryFile.index]? =
      none := Option.eq_none_iff_forall_ne_some.mpr missing
    simp only [missing']
    rfl

/-- A check that passes returns the end of the entry file: the table's last row is where the walk over the
file's bytes ends. -/
theorem validateCoordinates_eof {input : ParserView} {eof : FileSpan}
    (valid : input.validateCoordinates = .ok eof) : eof = eofFileSpan input.source := by
  have walked (bytes : List Nat) (pos : Position) :
      (bytes.foldl Position.advanceByte pos).byte = pos.byte + bytes.length := by
    induction bytes generalizing pos with
    | nil => rfl
    | cons byte rest ih =>
      rw [List.foldl_cons, ih, List.length_cons, Position.advanceByte, Position.step]
      split
      · simp only; omega
      · split <;> simp only <;> omega
  rw [← validateCoordinatesWork_result] at valid
  simp only [validateCoordinatesWork, work_bind_result, toListWork_result, (tablesLoop_eq ..).1,
    Array.emptyWithCapacity_eq, Array.empty_append, List.getElem?_toArray, List.getElem?_map,
    Array.getElem?_toList] at valid
  unfold eofFileSpan Project.fileAt
  cases found : input.source.project.entries[input.source.entryFile.index]? with
  | none => rw [found] at valid; cases valid
  | some file =>
    have last : (positionTable file).back? =
        some ((file.source.bytes.foldl Position.advanceByte {}).line,
          (file.source.bytes.foldl Position.advanceByte {}).column) := by
      simp [positionTable, List.getLast?_scanl]
    have size : (positionTable file).size - 1 = file.source.bytes.length := by
      simp [positionTable]
    simp only [found, Option.map_some, last, work_bind_result] at valid
    split at valid
    · cases valid
    · cases valid
      simp only [size, walked]
      simp only [Nat.zero_add]

/-! ## The stage -/

@[inline] private def viewStep :
    (s : List RetainedToken × Array (Located TokenValue)) →
      WorkM (WorkLoop.Next (·.1.length) s (Array (Located TokenValue)))
  | ([], tokens) => pure (.inl tokens)
  | (token :: rest, tokens) => do
    WorkM.charge 1
    return .inr ⟨(rest, tokens.push token.decoded), Nat.lt_succ_self _⟩

private def viewLoop (retained : List RetainedToken) (tokens : Array (Located TokenValue)) :
    WorkM (Array (Located TokenValue)) :=
  WorkLoop.run _ viewStep (retained, tokens)

private theorem viewLoop_eq (retained : List RetainedToken) (tokens : Array (Located TokenValue)) :
    (viewLoop retained tokens).result = tokens ++ (retained.map RetainedToken.decoded).toArray ∧
      (viewLoop retained tokens).cost = retained.length := by
  induction retained generalizing tokens with
  | nil =>
    rw [viewLoop, WorkLoop.run_eq]
    simp [viewStep, work_bind_result, work_bind_cost, work_pure_result, work_pure_cost]
  | cons token rest ih =>
    obtain ⟨same, cost⟩ := ih (tokens.push token.decoded)
    unfold viewLoop at *
    rw [WorkLoop.run_eq]
    simp only [viewStep, work_bind_result, work_bind_cost, work_pure_result, work_pure_cost, WorkM.charge_cost,
      Sum.elim_inr, List.length_cons]
    exact ⟨by simp [same], by omega⟩

/-- `TokenStream.parserView` with its charge: the tokens are read into a list and their decoded values
pushed into an array. -/
def parserViewWork (stream : TokenStream) : WorkM ParserView := do
  let retained ← toListWork stream.tokens
  let tokens ← viewLoop retained (Array.emptyWithCapacity stream.tokens.size)
  return ⟨stream.source, tokens⟩

@[simp] theorem parserViewWork_result (stream : TokenStream) :
    (parserViewWork stream).result = stream.parserView := by
  simp only [parserViewWork, work_bind_result, toListWork_result, (viewLoop_eq ..).1, work_pure_result,
    Array.emptyWithCapacity_eq, Array.empty_append]
  rfl

@[simp] theorem parserViewWork_cost (stream : TokenStream) :
    (parserViewWork stream).cost = 2 * stream.tokens.size := by
  simp only [parserViewWork, work_bind_cost, toListWork_cost, toListWork_result, (viewLoop_eq ..).2,
    work_pure_cost, Array.length_toList]
  omega

/-- What `ParserEngine.run` does once the coordinates pass: one run of the machine, whose final cursor
gives both the answer and the steps. `eof` is the end of the entry file. -/
def machine {count : Nat} {g : SharedGrammar count} (parser : ParserEngine g) (input : ParserView)
    (eof : FileSpan) : Option (Except ParseRefusal (Parsed (g.value g.start))) × Nat :=
  let (c, value) := parseSymbol parser.table input.tokens input.source.slice eof g.start
    ⟨0, slice0, none, 0⟩ (parser.stepsPerToken * (input.tokens.size + 1))
  let span := (input.tokens[c.offset]?.map Located.span).getD eof
  (match value with
    | .error .exhausted => none
    | .error .malformed =>
      let cause := if c.offset < input.tokens.size then MalformedCause.unexpectedToken else .unexpectedEnd
      some (.error (.malformed parser.malformedRule cause span))
    | .ok ast =>
      if c.offset != input.tokens.size then
        some (.error (.malformed parser.malformedRule .trailingTokens span))
      else
        match c.firstUnsupportedHit with
        | some (hitSpan, cause) =>
          let rule := match cause with
            | .production _ => parser.unsupportedProductionRule
            | .nonDecimal _ => parser.unsupportedLiteralRule
          some (.error (.unsupported rule cause hitSpan c.required))
        | none => some (.ok ⟨input.source, ast⟩),
    c.steps + 1)

/-- `ParserEngine.run` with the charge of its coordinate check; the machine charges its own steps. -/
def engineWork {count : Nat} {g : SharedGrammar count} (parser : ParserEngine g) (input : ParserView) :
    WorkM (Option (Except ParseRefusal (Parsed (g.value g.start)))) := do
  match ← validateCoordinatesWork input with
  | .error (span, reason) =>
    WorkM.charge 1
    return some (.error (.invalidStream span reason))
  | .ok eof => WorkM.account (machine parser input eof)

/-- The engine's answer, and a charge of the coordinate check and the steps the engine reports. -/
theorem engineWork_eq {count : Nat} {g : SharedGrammar count} (parser : ParserEngine g) (input : ParserView) :
    (engineWork parser input).result = (parser.run input).2 ∧
      (engineWork parser input).cost = (validateCoordinatesWork input).cost + (parser.run input).1 := by
  simp only [engineWork, work_bind_result, work_bind_cost, validateCoordinatesWork_result, ParserEngine.run,
    ParserView.invalidLocation]
  cases valid : input.validateCoordinates with
  | error bad => exact ⟨rfl, rfl⟩
  | ok eof =>
    cases validateCoordinates_eof valid
    simp only [machine, WorkM.account]
    generalize parseSymbol parser.table input.tokens input.source.slice (eofFileSpan input.source) g.start
      ⟨0, slice0, none, 0⟩ (parser.stepsPerToken * (input.tokens.size + 1)) = ran
    obtain ⟨c, value⟩ := ran
    cases value with
    | error failure => cases failure <;> exact ⟨rfl, rfl⟩
    | ok ast =>
      dsimp only
      split
      · exact ⟨rfl, rfl⟩
      · cases c.firstUnsupportedHit with
        | none => exact ⟨rfl, rfl⟩
        | some hit => exact ⟨rfl, rfl⟩

/-- The registered parser stage with its charge. -/
def parserStageWork (slice : Slice) (stream : TokenStream) :
    WorkM (Except ParseRefusal (Parsed ((sliceGrammar slice).value (sliceGrammar slice).start))) := do
  let view ← parserViewWork stream
  let ⟨answer, ran⟩ ← (engineWork (sliceParser slice) view).attach
  return answer.get (by rw [← ran, (engineWork_eq ..).1]; exact sliceParser_nonExhausted slice view)

/-- The registered parser, as the driver calls it. -/
def parse (slice : Slice) (stream : TokenStream) :
    Except ParseRefusal (Parsed ((sliceGrammar slice).value (sliceGrammar slice).start)) :=
  (Interfaces.parserEntry (sliceParser slice) (sliceParser_nonExhausted slice)).run stream

/-- Forgetting the charge gives the registered parser's result. -/
@[simp] theorem parserStageWork_result (slice : Slice) (stream : TokenStream) :
    (parserStageWork slice stream).result = parse slice stream := by
  apply Option.some.inj
  rw [parse, Interfaces.parserEntry_run_eq_some]
  simp only [parserStageWork, work_bind_result, work_pure_result, WorkM.attach, Option.some_get,
    (engineWork_eq ..).1, parserViewWork_result]

/-! ## The bound -/

/-- The bytes of every file of a project. -/
def projectBytes (source : Source) : Nat := (source.project.files.map fun file => file.source.bytes.length).sum

theorem entryBytes_le (source : Source) : Lex.entryBytes source ≤ projectBytes source := by
  unfold Lex.entryBytes projectBytes Project.files Project.fileAt
  rw [← Array.getElem?_toList]
  generalize source.project.entries.toList = files
  generalize source.entryFile.index = index
  induction files generalizing index with
  | nil => simp
  | cons file rest ih =>
    cases index with
    | zero => simp
    | succ index => simpa using Nat.le_trans (ih index) (Nat.le_add_left _ _)

theorem validateCoordinatesWork_cost (input : ParserView) :
    (validateCoordinatesWork input).cost ≤
      2 * projectBytes input.source + 3 * input.source.project.files.length + 9 * input.tokens.size + 2 := by
  unfold projectBytes Project.files
  simp only [validateCoordinatesWork, work_bind_cost, toListWork_cost, toListWork_result, WorkM.charge_cost,
    (tablesLoop_eq ..).2, Array.length_toList]
  split
  · simp only [work_pure_cost]; omega
  · split
    · simp only [work_pure_cost]; omega
    · have scan := (tokensCheck_eq (tablesLoop input.source.project.entries.toList
        (Array.emptyWithCapacity input.source.project.entries.size)).result input.tokens.toList).2
      rw [Array.length_toList] at scan
      simp only [work_bind_cost, toListWork_cost, toListWork_result]
      split <;> simp only [work_pure_cost] <;> omega

/-- The static step budget of the registered machine for each token. -/
theorem stepsPerToken_eq (slice : Slice) : (sliceParser slice).stepsPerToken = 27589 := by
  change linearStepsPerToken _ _ _ = _
  have frame : earlySharedGrammar.maxFrameCost = 57 := by
    unfold SharedGrammar.maxFrameCost
    rw [← Array.foldl_toList]
    change ((GrammarData.productionIds.map earlyProduction).toArray.toList.foldl _ _) = _
    rw [List.toList_toArray]
    decide +kernel
  have children : earlySharedGrammar.maxNonterminals = 3 := by
    unfold SharedGrammar.maxNonterminals
    rw [← Array.foldl_toList]
    change ((GrammarData.productionIds.map earlyProduction).toArray.toList.foldl _ _) = _
    rw [List.toList_toArray]
    decide +kernel
  rw [frame, children]
  rfl

/-- **The parser stage's charge is linear in the project and the tokens**, on acceptance and refusal. -/
theorem parserStageWork_cost (slice : Slice) (stream : TokenStream) :
    (parserStageWork slice stream).cost ≤
      2 * projectBytes stream.source + 3 * stream.source.project.files.length +
        27600 * stream.tokens.size + 27591 := by
  have size : stream.parserView.tokens.size = stream.tokens.size := by
    simp [TokenStream.parserView]
  have checked := validateCoordinatesWork_cost stream.parserView
  have steps := sliceParser_steps_le slice stream.parserView
  rw [stepsPerToken_eq, size] at steps
  rw [size, show stream.parserView.source = stream.source from rfl] at checked
  simp only [parserStageWork, work_bind_cost, parserViewWork_cost, parserViewWork_result, WorkM.attach,
    work_pure_cost, (engineWork_eq ..).2]
  omega

/-! ## What compiled code runs -/

/-- The charged parser stage of one slice, the parser it computes and its bound. -/
def parseBounded (slice : Slice) :
    BoundedWork (parse slice) fun stream =>
      2 * projectBytes stream.source + 3 * stream.source.project.files.length + 27600 * stream.tokens.size + 27591 :=
  ⟨parserStageWork slice, parserStageWork_result slice, parserStageWork_cost slice⟩

/-- The code of `parse` (`parse_eq_run`). -/
def parseRun (slice : Slice) (stream : TokenStream) :
    Except ParseRefusal (Parsed ((sliceGrammar slice).value (sliceGrammar slice).start)) :=
  (parseBounded slice).run stream

/-- The compiler runs the bounded charged stage for the registered parser, wherever this module is imported. -/
@[csimp] theorem parse_eq_run : @parse = @parseRun :=
  funext fun slice => (parseBounded slice).run_eq.symm

end Concrete.ParserWork

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- this module realizes the equation lemmas of its definitions, once, so every importer shares one realization.
#guard_msgs (drop info) in #print axioms Concrete.ParserWork.projectBytes.eq_1
