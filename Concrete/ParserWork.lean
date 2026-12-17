import Concrete.Interfaces.Pipeline
import Concrete.SealedEquations.Interfaces.Pipeline
import ConcreteSpec.SealedEquations.StageInterface
import Concrete.LexWorkBound

/-!
# The registered parser's entry with a charge for the work it does

The registered parser checks every token's coordinates before its machine starts
(`ParserView.invalidLocation`), computes the end of the entry file (`eofFileSpan`), and then runs the
LL(1) machine, which counts its own steps. Only the last had a charge. Here the first two have
one, attached to each pass, and the machine keeps its count:

* `validateCoordinatesWork_result`, `eofFileSpanWork_result`: the charged functions give the sealed
  functions' results on every input;
* `parserStageWork_result`: the charged stage gives the registered stage's result;
* `parserStageWork_cost`: the stage's charge is linear in the project's bytes and files and the tokens.

One unit is the same as in `Concrete.LexWork`: one cell visited or built in one pass, one byte moved
by a primitive, or one test of a function that does not loop. The machine's unit is its own: one production
entered, one right-hand side position visited, or one constructor of an action built
(`Derives`, `Action.eval`). `tokenLocation` and `positionsWork` restate two functions that the sealed file
keeps private; the equalities are what ties them to the executed ones.
-/

namespace Concrete.ParserWork
open ConcreteSpec ConcreteSpec.StageInterface ConcreteSpec.StageGrammar
open ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan
open Concrete.Lex (toArrayWork toListWork mapWork mapMeasured foldlWork work_bind_result work_bind_cost
  work_pure_result work_pure_cost toArrayWork_result mapWork_result mapMeasured_result foldlWork_result
  toArrayWork_cost mapWork_cost mapMeasured_cost foldlWork_cost)

/-! ## The coordinate check -/

/-- `List.scanl`, one unit for each cell built after the first. -/
def scanlWork {α β : Type} (f : β → α → β) : β → List α → WorkM (List β)
  | acc, [] => pure [acc]
  | acc, a :: rest => do
    WorkM.charge 1
    return acc :: (← scanlWork f (f acc a) rest)

@[simp] theorem scanlWork_result {α β : Type} (f : β → α → β) (acc : β) (cells : List α) :
    (scanlWork f acc cells).result = cells.scanl f acc := by
  induction cells generalizing acc with
  | nil => rfl
  | cons _ _ ih => simp [scanlWork, work_bind_result, work_pure_result, ih]

@[simp] theorem scanlWork_cost {α β : Type} (f : β → α → β) (acc : β) (cells : List α) :
    (scanlWork f acc cells).cost = cells.length := by
  induction cells generalizing acc with
  | nil => rfl
  | cons _ _ ih => simp [scanlWork, work_bind_cost, work_pure_cost, ih, Nat.add_comm]

/-- `List.findSome?`, with a fixed charge for each cell visited. -/
def findSomeWork {α β : Type} (each : Nat) (f : α → Option β) : List α → WorkM (Option β)
  | [] => pure none
  | a :: rest => do
    WorkM.charge each
    match f a with
    | some b => return some b
    | none => findSomeWork each f rest

@[simp] theorem findSomeWork_result {α β : Type} (each : Nat) (f : α → Option β) (cells : List α) :
    (findSomeWork each f cells).result = cells.findSome? f := by
  induction cells with
  | nil => rfl
  | cons a _ ih =>
    simp only [findSomeWork, work_bind_result, List.findSome?_cons]
    cases f a with
    | none => exact ih
    | some => rfl

theorem findSomeWork_cost {α β : Type} (each : Nat) (f : α → Option β) (cells : List α) :
    (findSomeWork each f cells).cost ≤ each * cells.length := by
  induction cells with
  | nil => exact Nat.zero_le _
  | cons a _ ih =>
    simp only [findSomeWork, work_bind_cost, WorkM.charge_cost, List.length_cons, Nat.mul_succ]
    cases f a with
    | none => simp only; omega
    | some => simp only [work_pure_cost]; omega

/-- The line and column at each byte offset of a file, its end included. -/
def positionsWork (source : SourceText) : WorkM (Array (Nat × Nat)) := do
  let positions ← scanlWork Position.advanceByte {} source.bytes
  toArrayWork (← mapWork (fun pos => (pos.line, pos.column)) positions)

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

/-- `ParserView.validateCoordinates` with its charge: one table for each file of the project, then one
check for each token up to the first that fails. -/
def validateCoordinatesWork (input : ParserView) :
    WorkM (Except (FileSpan × LocationRefusal) FileSpan) := do
  let files ← toListWork input.source.project.entries
  let files ← toArrayWork (← mapMeasured (fun file => positionsWork file.source) files)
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
      match ← findSomeWork 8 (fun token => (tokenLocation files token.span).map fun reason =>
          (token.span, reason)) tokens with
      | some bad => return .error bad
      | none => return .ok ⟨entry, positions.size - 1, positions.size - 1, line, col⟩

/-- The table each file of the project gets. -/
private def positionTable (file : File) : Array (Nat × Nat) :=
  ((file.source.bytes.scanl Position.advanceByte {}).map fun pos => (pos.line, pos.column)).toArray

private theorem positionsWork_result (file : File) :
    (positionsWork file.source).result = positionTable file := by
  simp only [positionsWork, work_bind_result, scanlWork_result, mapWork_result, toArrayWork_result,
    positionTable]

/-- Forgetting the charge gives the sealed check's result on every view. -/
theorem validateCoordinatesWork_result (input : ParserView) :
    (validateCoordinatesWork input).result = input.validateCoordinates := by
  simp only [validateCoordinatesWork, work_bind_result, toListWork, work_pure_result,
    toArrayWork_result, mapMeasured_result, positionsWork_result]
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
      simp only [last, work_bind_result, findSomeWork_result, work_pure_result]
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

/-- `ParserView.invalidLocation` with its charge. -/
def invalidLocationWork (input : ParserView) : WorkM (Option (FileSpan × LocationRefusal)) := do
  match ← validateCoordinatesWork input with
  | .error bad => return some bad
  | .ok _ => return none

@[simp] theorem invalidLocationWork_result (input : ParserView) :
    (invalidLocationWork input).result = input.invalidLocation := by
  simp only [invalidLocationWork, work_bind_result, validateCoordinatesWork_result, ParserView.invalidLocation]
  cases input.validateCoordinates <;> rfl

/-- `eofFileSpan` with its charge: one pass over the entry file. -/
def eofFileSpanWork (source : Source) : WorkM FileSpan := do
  WorkM.charge 1
  match source.project.fileAt source.entryFile with
  | none => return ⟨source.entryFile, 0, 0, 1, 1⟩
  | some file =>
    let pos ← foldlWork Position.advanceByte {} file.source.bytes
    return ⟨source.entryFile, pos.byte, pos.byte, pos.line, pos.column⟩

theorem eofFileSpanWork_result (source : Source) : (eofFileSpanWork source).result = eofFileSpan source := by
  simp only [eofFileSpanWork, work_bind_result, eofFileSpan]
  cases source.project.fileAt source.entryFile with
  | none => rfl
  | some => simp only [work_bind_result, foldlWork_result, work_pure_result]

/-! ## The stage -/

/-- `TokenStream.parserView` with its charge: the array is read into a list, mapped and built again. -/
def parserViewWork (stream : TokenStream) : WorkM ParserView := do
  let tokens ← toListWork stream.tokens
  return ⟨stream.source, ← toArrayWork (← mapWork RetainedToken.decoded tokens)⟩

@[simp] theorem parserViewWork_result (stream : TokenStream) :
    (parserViewWork stream).result = stream.parserView := by
  simp only [parserViewWork, toListWork, work_bind_result, work_pure_result, mapWork_result, toArrayWork_result]
  rfl

/-- The registered parser stage with its charge: the parser's view, the coordinate check, the end of
the file when the check passes, and the machine's own step count. -/
def parserStageWork (slice : Slice) (stream : TokenStream) :
    WorkM (Except ParseRefusal (Parsed ((sliceGrammar slice).value (sliceGrammar slice).start))) := do
  let view ← parserViewWork stream
  if (← invalidLocationWork view).isNone then discard (eofFileSpanWork view.source)
  WorkM.account ((Interfaces.parserEntry (sliceParser slice) (sliceParser_nonExhausted slice)).run stream,
    ((sliceParser slice).run view).1)

/-- Forgetting the charge gives the registered parser's result. -/
@[simp] theorem parserStageWork_result (slice : Slice) (stream : TokenStream) :
    (parserStageWork slice stream).result =
      (Interfaces.parserEntry (sliceParser slice) (sliceParser_nonExhausted slice)).run stream := by
  simp only [parserStageWork, work_bind_result]
  split <;> rfl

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

private theorem positionsWork_cost (file : File) :
    (positionsWork file.source).cost = 3 * file.source.bytes.length + 2 := by
  simp only [positionsWork, work_bind_cost, scanlWork_cost, scanlWork_result, mapWork_cost, mapWork_result,
    toArrayWork_cost, List.length_map, List.length_scanl]
  omega

theorem invalidLocationWork_cost (input : ParserView) :
    (invalidLocationWork input).cost ≤
      3 * projectBytes input.source + 5 * input.source.project.files.length + 9 * input.tokens.size + 2 := by
  have tables : (input.source.project.files.map fun file => (positionsWork file.source).cost).sum =
      3 * projectBytes input.source + 2 * input.source.project.files.length := by
    unfold projectBytes
    simp only [positionsWork_cost]
    induction input.source.project.files with
    | nil => rfl
    | cons file rest ih =>
      simp only [List.map_cons, List.sum_cons, List.length_cons, ih]
      omega
  have checked : (validateCoordinatesWork input).cost ≤
      3 * projectBytes input.source + 5 * input.source.project.files.length + 9 * input.tokens.size + 2 := by
    unfold Project.files at tables ⊢
    simp only [validateCoordinatesWork, work_bind_cost, toListWork, work_bind_result, WorkM.charge_cost,
      work_pure_cost, work_pure_result, mapMeasured_cost, toArrayWork_cost, mapMeasured_result, toArrayWork_result,
      List.length_map, tables, Array.length_toList]
    split
    · simp only [work_pure_cost]; omega
    · split
      · simp only [work_pure_cost]; omega
      · simp only [work_bind_cost, WorkM.charge_cost, work_pure_cost, work_bind_result, work_pure_result]
        have scan := findSomeWork_cost 8 (fun token : Located TokenValue =>
          (tokenLocation (input.source.project.entries.toList.map fun file =>
            (positionsWork file.source).result).toArray token.span).map fun reason => (token.span, reason))
          input.tokens.toList
        rw [Array.length_toList] at scan
        split <;> simp only [work_pure_cost] <;> omega
  simp only [invalidLocationWork, work_bind_cost]
  split <;> simpa only [work_pure_cost, Nat.add_zero] using checked

theorem eofFileSpanWork_cost (source : Source) : (eofFileSpanWork source).cost = Lex.entryBytes source + 1 := by
  simp only [eofFileSpanWork, Lex.entryBytes, work_bind_cost, WorkM.charge_cost]
  cases source.project.fileAt source.entryFile with
  | none => rfl
  | some file => simp only [work_bind_cost, foldlWork_cost, work_pure_cost, Option.map_some, Option.getD_some]; omega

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
      4 * projectBytes stream.source + 5 * stream.source.project.files.length +
        27601 * stream.tokens.size + 27592 := by
  have view := parserViewWork_result stream
  have size : stream.parserView.tokens.size = stream.tokens.size := by
    simp [TokenStream.parserView]
  have checked := invalidLocationWork_cost stream.parserView
  have steps := sliceParser_steps_le slice stream.parserView
  have eof := eofFileSpanWork_cost stream.source
  have entry := entryBytes_le stream.source
  have viewed : (parserViewWork stream).cost = 3 * stream.tokens.size := by
    simp only [parserViewWork, toListWork, work_bind_cost, work_bind_result, WorkM.charge_cost, work_pure_cost,
      work_pure_result, mapWork_cost, mapWork_result, toArrayWork_cost, List.length_map, Array.length_toList]
    omega
  rw [stepsPerToken_eq, size] at steps
  change _ ≤ 3 * projectBytes stream.source + 5 * stream.source.project.files.length + 9 * stream.parserView.tokens.size + 2 at checked
  rw [size] at checked
  simp only [parserStageWork, work_bind_cost, view, viewed]
  split
  · change _ + (_ + ((eofFileSpanWork stream.source).cost + 0 + ((sliceParser slice).run stream.parserView).1)) ≤ _
    omega
  · simp only [WorkM.account_cost]
    omega

end Concrete.ParserWork

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- this module realizes the equation lemmas of its definitions, once, so every importer shares one realization.
#guard_msgs (drop info) in #print axioms Concrete.ParserWork.projectBytes.eq_1
