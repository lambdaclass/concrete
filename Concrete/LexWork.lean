import Concrete.Lex

/-!
# The lexer that runs, with a charge for the work it does

`lexStreamWork` is the scanner `Lex.lexStream` with a charge attached to each unit of work where the
work is done, in the charge type the later stages already use (`ConcreteSpec.WorkM`).
`lexStreamWork_result`: forgetting the charge gives exactly `lexStream`'s result, accepted stream or
refusal, for every source. `Concrete.LexWorkBound` bounds the charge.

**It is the code that runs.** `lexStream_eq_run` (`@[csimp]`, in `Concrete.LexWorkBound`) makes the
compiler emit `lexStreamRun` for every use of `lexStream`: the result of `lexStreamBounded`, a
`BoundedWork` that holds `lexStreamWork` and the proof of its bound (`lexStreamWork_cost`). The scan the
root runs is therefore the scan whose charge is bounded; another scan in its place needs a bound proof of
its own. Likewise `lexLossless` (`lexLosslessBounded`) and `lex`. There is one traversal, not a fast one
beside a counted one. `lexStream`'s own definition in `Concrete.Lex` is what the correctness theorems are
about, and no command runs it.

Lean does not stop a function of this module from reading a charge's result and dropping its cost.
`WorkM`'s fields are public: the sealed `ConcreteSpec/StageInterface.lean` and the specification's own
exits read them, and hiding them is a change for the reseal (Lean's `private` is per file, so no
declaration can let the roots end a charge and forbid this module's other functions to).
`scripts/checks/compiler/ssa_metering.lean` ("The front end's compiled code") checks the code the
compiler builds:
* the driver reaches these roots, not the definitions they replace;
* no function reached from a root, before the compiler optimizes it, reads a charge's result or cost,
  takes a charge apart, holds one as data, leaves one unused, or ends one outside a root;
* every recursive function reached is a reviewed loop, and every toolchain function called is
  constant-time or called from a reviewed site.

**One unit** is one list or array cell visited or built in one pass, one byte moved by a primitive
of the runtime, or one test of a function that neither loops nor recurses. A function of the last
kind carries a numeral: the number of cells it can look at (`decodeStepWork`, `decodeSuffixWork`,
`byteLiteralWork`). A scanner that reads a cell twice pays twice: `rescanSpell` is the string arm
before ISS-0200 and pays for both walks to the end of the file. No linear bound holds for it
(`rescan_unbounded`), so it cannot be the lexer's bounded root.

**Every pass is a loop** that carries its total and charges it where it ends (`WorkM.thread`), so its
definition is its compiled form and the native stack stays constant. What the passes pay for:

* a list built by a loop is built reversed, and reversing it is a second pass, charged
  (`WorkM.reverse`). There is no `List.foldr` in the scanner: the toolchain runs it on an array it
  first copies the list to, two passes for one;
* an array is built from a list in two passes, one that measures the list to reserve the capacity and
  one that writes each cell (`toArrayWork`, `byteArrayWork`), so no write moves the array;
* a split of a list is one walk (`foldTakeWork`), not one for `take` and one for `drop`;
* a byte copied from the source, or from a decoded string to the retained token, is paid where
  it is copied (`pieceBytes`); a character appended to a text pays its bytes and twice as much again
  for the growth of the buffer (`textLoop`).

Arithmetic on `Nat` is one unit whatever the width of the number. The numbers here are byte offsets,
lines and columns, the totals themselves, and the value of an integer token, which has at most
`integerDigitLimit` digits. Reference counting and allocation are not counted. That each charge covers
what its loop does in a step is a reading of the definitions, not a theorem.
-/

namespace Concrete
open ConcreteSpec

/-- A charged function, the function it computes and a bound on its charge. `run` takes the result and
leaves the charge: it is where a charge of the compiled front end ends. The roots the compiler runs for the
front end (`Lex.lexStreamRun`, `Lex.lexLosslessRun`, `ParserWork.parseRun`, `ElaborationWork.elaborateRun`)
are each `run` of one `BoundedWork`, so the computation a root runs is the one whose charge is proved within
`bound`, for every input. -/
structure BoundedWork {α β : Type} (spec : α → β) (bound : α → Nat) where
  work : α → WorkM β
  result_eq : ∀ input, (work input).result = spec input
  cost_le : ∀ input, (work input).cost ≤ bound input

namespace BoundedWork
variable {α β : Type} {spec : α → β} {bound : α → Nat}

/-- The result of the bounded work, with its charge left. -/
@[inline] def run (bounded : BoundedWork spec bound) (input : α) : β := (bounded.work input).result

theorem run_eq (bounded : BoundedWork spec bound) : bounded.run = spec := funext bounded.result_eq

end BoundedWork
end Concrete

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

/-! ## List passes

Every pass is a loop that carries its total and charges it where it ends, so the definition is also the
code that runs: constant native stack, and no second version of it (`WorkM.thread`). A pass that builds a list
builds it reversed and pays again to reverse it. -/

section ListPasses
variable {α β : Type}

/-- The cells counted are the units charged. -/
private def lengthLoop : List α → Nat → WorkM Nat
  | [], count => do
    WorkM.charge count
    return count
  | _ :: rest, count => lengthLoop rest (count + 1)

@[inline] def lengthWork (cells : List α) : WorkM Nat := lengthLoop cells 0

@[specialize] private def mapLoop (f : α → β) : List α → List β → Nat → WorkM (List β)
  | [], acc, spent => do
    WorkM.charge spent
    WorkM.reverse acc
  | a :: rest, acc, spent => mapLoop f rest (f a :: acc) (spent + 1)

@[inline] def mapWork (f : α → β) (cells : List α) : WorkM (List β) := mapLoop f cells [] 0

@[specialize] private def foldlLoop (f : β → α → β) : β → List α → Nat → WorkM β
  | acc, [], spent => do
    WorkM.charge spent
    return acc
  | acc, a :: rest, spent => foldlLoop f (f acc a) rest (spent + 1)

@[inline] def foldlWork (f : β → α → β) (acc : β) (cells : List α) : WorkM β := foldlLoop f acc cells 0

@[specialize] private def foldTakeLoop (f : β → α → β) : Nat → β → List α → Nat → WorkM (β × List α)
  | n + 1, acc, a :: rest, spent => foldTakeLoop f n (f acc a) rest (spent + 1)
  | _, acc, rest, spent => do
    WorkM.charge spent
    return (acc, rest)

/-- Fold over the first `n` cells and return the cells after them: one walk for `take` and `drop`. -/
@[inline] def foldTakeWork (f : β → α → β) (n : Nat) (acc : β) (cells : List α) : WorkM (β × List α) :=
  foldTakeLoop f n acc cells 0

private def pushLoop : List α → Array α → Nat → WorkM (Array α)
  | [], acc, spent => do
    WorkM.charge spent
    return acc
  | a :: rest, acc, spent => pushLoop rest (acc.push a) (spent + 1)

/-- Measure the list to reserve the array's capacity, then push every cell: no push moves the array. -/
def toArrayWork (cells : List α) : WorkM (Array α) := do
  let count ← lengthWork cells
  pushLoop cells (Array.emptyWithCapacity count) 0

/-- The primitive that turns an array into a list moves every cell once. -/
def toListWork (cells : Array α) : WorkM (List α) := do
  WorkM.charge cells.size
  return cells.toList

private theorem lengthLoop_eq (cells : List α) (count : Nat) :
    (lengthLoop cells count).result = count + cells.length ∧
      (lengthLoop cells count).cost = count + cells.length := by
  induction cells generalizing count with
  | nil => exact ⟨rfl, rfl⟩
  | cons _ _ ih =>
    obtain ⟨same, cost⟩ := ih (count + 1)
    simp only [lengthLoop, List.length_cons]
    omega

@[simp] theorem lengthWork_result (cells : List α) : (lengthWork cells).result = cells.length := by
  simp [lengthWork, (lengthLoop_eq cells 0).1]

@[simp] theorem lengthWork_cost (cells : List α) : (lengthWork cells).cost = cells.length := by
  simp [lengthWork, (lengthLoop_eq cells 0).2]

private theorem mapLoop_eq (f : α → β) (cells : List α) (acc : List β) (spent : Nat) :
    (mapLoop f cells acc spent).result = acc.reverse ++ cells.map f ∧
      (mapLoop f cells acc spent).cost = spent + acc.length + 2 * cells.length := by
  induction cells generalizing acc spent with
  | nil => simp [mapLoop, work_bind_result, work_bind_cost]
  | cons a rest ih =>
    obtain ⟨same, cost⟩ := ih (f a :: acc) (spent + 1)
    refine ⟨by simp [mapLoop, same], ?_⟩
    simp only [mapLoop, cost, List.length_cons]
    omega

@[simp] theorem mapWork_result (f : α → β) (cells : List α) :
    (mapWork f cells).result = cells.map f := by
  simp [mapWork, (mapLoop_eq f cells [] 0).1]

@[simp] theorem mapWork_cost (f : α → β) (cells : List α) : (mapWork f cells).cost = 2 * cells.length := by
  simp [mapWork, (mapLoop_eq f cells [] 0).2]

private theorem foldlLoop_eq (f : β → α → β) (acc : β) (cells : List α) (spent : Nat) :
    (foldlLoop f acc cells spent).result = cells.foldl f acc ∧
      (foldlLoop f acc cells spent).cost = spent + cells.length := by
  induction cells generalizing acc spent with
  | nil => exact ⟨rfl, rfl⟩
  | cons a rest ih =>
    obtain ⟨same, cost⟩ := ih (f acc a) (spent + 1)
    refine ⟨same, ?_⟩
    simp only [foldlLoop, cost, List.length_cons]
    omega

@[simp] theorem foldlWork_result (f : β → α → β) (acc : β) (cells : List α) :
    (foldlWork f acc cells).result = cells.foldl f acc := (foldlLoop_eq f acc cells 0).1

@[simp] theorem foldlWork_cost (f : β → α → β) (acc : β) (cells : List α) :
    (foldlWork f acc cells).cost = cells.length := by
  simp [foldlWork, (foldlLoop_eq f acc cells 0).2]

private theorem foldTakeLoop_eq (f : β → α → β) (n : Nat) (acc : β) (cells : List α) (spent : Nat) :
    (foldTakeLoop f n acc cells spent).result = ((cells.take n).foldl f acc, cells.drop n) ∧
      (foldTakeLoop f n acc cells spent).cost = spent + min n cells.length := by
  induction cells generalizing n acc spent with
  | nil => cases n <;> simp [foldTakeLoop, work_bind_result, work_bind_cost, work_pure_result, work_pure_cost]
  | cons a rest ih =>
    cases n with
    | zero => simp [foldTakeLoop, work_bind_result, work_bind_cost, work_pure_result, work_pure_cost]
    | succ n =>
      obtain ⟨same, cost⟩ := ih n (f acc a) (spent + 1)
      refine ⟨same, ?_⟩
      simp only [foldTakeLoop, cost, List.length_cons]
      omega

@[simp] theorem foldTakeWork_result (f : β → α → β) (n : Nat) (acc : β) (cells : List α) :
    (foldTakeWork f n acc cells).result = ((cells.take n).foldl f acc, cells.drop n) :=
  (foldTakeLoop_eq f n acc cells 0).1

@[simp] theorem foldTakeWork_cost (f : β → α → β) (n : Nat) (acc : β) (cells : List α) :
    (foldTakeWork f n acc cells).cost = min n cells.length := by
  simp [foldTakeWork, (foldTakeLoop_eq f n acc cells 0).2]

private theorem pushLoop_eq (cells : List α) (acc : Array α) (spent : Nat) :
    (pushLoop cells acc spent).result = acc ++ cells.toArray ∧
      (pushLoop cells acc spent).cost = spent + cells.length := by
  induction cells generalizing acc spent with
  | nil => simp [pushLoop, work_bind_result, work_bind_cost, work_pure_result, work_pure_cost]
  | cons a rest ih =>
    obtain ⟨same, cost⟩ := ih (acc.push a) (spent + 1)
    refine ⟨by simp [pushLoop, same], ?_⟩
    simp only [pushLoop, cost, List.length_cons]
    omega

@[simp] theorem toArrayWork_result (cells : List α) : (toArrayWork cells).result = cells.toArray := by
  simp [toArrayWork, work_bind_result, (pushLoop_eq cells _ 0).1]

@[simp] theorem toArrayWork_cost (cells : List α) : (toArrayWork cells).cost = 2 * cells.length := by
  simp only [toArrayWork, work_bind_cost, lengthWork_cost, (pushLoop_eq cells _ 0).2]
  omega

@[simp] theorem toListWork_result (cells : Array α) : (toListWork cells).result = cells.toList := rfl

@[simp] theorem toListWork_cost (cells : Array α) : (toListWork cells).cost = cells.size := rfl

end ListPasses

private def bytesLoop : List UInt8 → ByteArray → Nat → WorkM ByteArray
  | [], acc, spent => do
    WorkM.charge spent
    return acc
  | byte :: rest, acc, spent => bytesLoop rest (acc.push byte) (spent + 1)

/-- The byte array of a list: measured, then each byte written once. -/
def byteArrayWork (bytes : List UInt8) : WorkM ByteArray := do
  let count ← lengthWork bytes
  bytesLoop bytes (ByteArray.emptyWithCapacity count) 0

private theorem bytesLoop_eq (bytes : List UInt8) (acc : ByteArray) (spent : Nat) :
    (bytesLoop bytes acc spent).result = ⟨acc.data ++ bytes.toArray⟩ ∧
      (bytesLoop bytes acc spent).cost = spent + bytes.length := by
  induction bytes generalizing acc spent with
  | nil => simp [bytesLoop, work_bind_result, work_bind_cost, work_pure_result, work_pure_cost]
  | cons byte rest ih =>
    obtain ⟨same, cost⟩ := ih (acc.push byte) (spent + 1)
    refine ⟨by simp only [bytesLoop, same]; exact congrArg ByteArray.mk (by simp [ByteArray.push]), ?_⟩
    simp only [bytesLoop, cost, List.length_cons]
    omega

@[simp] theorem byteArrayWork_result (bytes : List UInt8) : (byteArrayWork bytes).result = ⟨bytes.toArray⟩ := by
  simp only [byteArrayWork, work_bind_result, (bytesLoop_eq bytes _ 0).1]
  exact congrArg ByteArray.mk (Array.empty_append ..)

@[simp] theorem byteArrayWork_cost (bytes : List UInt8) : (byteArrayWork bytes).cost = 2 * bytes.length := by
  simp only [byteArrayWork, work_bind_cost, lengthWork_cost, (bytesLoop_eq bytes _ 0).2]
  omega

/-! ## Decoding -/

/-- `decodeStep` looks at no more than four bytes and builds a chunk of no more than four, which the loop
then measures. -/
@[inline] def decodeStepWork (off : Nat) (input : List UInt8) : WorkM (Except DecodeError (ScalarStep input)) := do
  WorkM.charge 12
  return decodeStep off input

private def decodeLoopWork (source : Bool) :
    Nat → Nat → List UInt8 → List Nat → Nat → WorkM (Except DecodeError (List Nat))
  | _, _, [], acc, spent => do
    WorkM.charge spent
    return .ok (← WorkM.reverse acc)
  | 0, off, _ :: _, _, spent => do
    WorkM.charge spent
    return .error ⟨off, .truncated⟩
  | fuel + 1, off, a :: bs, acc, spent =>
    WorkM.thread spent (decodeStepWork off (a :: bs)) fun step spent =>
      match step with
      | .error e => do
        WorkM.charge spent
        return .error e
      | .ok s =>
        if source && s.value == 0 then do
          WorkM.charge spent
          return .error ⟨off, .nul⟩
        else if source && s.value == 0xFEFF then do
          WorkM.charge spent
          return .error ⟨off, .bom⟩
        else decodeLoopWork source fuel (off + s.chunk.length) s.rest (s.value :: acc) spent

def checkSourceWork (bytes : List UInt8) : WorkM (Except DecodeError (List Nat)) := do
  let fuel ← lengthWork bytes
  decodeLoopWork true fuel 0 bytes [] 0

private theorem decodeLoopWork_eq (source : Bool) (fuel off : Nat) (input : List UInt8) (acc : List Nat)
    (spent : Nat) :
    (decodeLoopWork source fuel off input acc spent).result = decodeFuel source fuel off input acc ∧
      (decodeLoopWork source fuel off input acc spent).cost ≤ spent + 13 * input.length + acc.length := by
  induction fuel generalizing off input acc spent with
  | zero =>
    cases input <;>
      simp [decodeLoopWork, decodeFuel, work_bind_result, work_bind_cost, work_pure_result, work_pure_cost]
    omega
  | succ fuel ih =>
    cases input with
    | nil =>
      simp [decodeLoopWork, decodeFuel, work_bind_result, work_bind_cost, work_pure_result, work_pure_cost]
    | cons a bs =>
      simp only [decodeLoopWork, decodeFuel, WorkM.thread_eq, decodeStepWork, work_bind_result, work_bind_cost,
        work_pure_result, work_pure_cost, WorkM.charge_cost]
      have many : (a :: bs).length = bs.length + 1 := rfl
      cases decodeStep off (a :: bs) with
      | error => refine ⟨?_, ?_⟩ <;> simp [work_pure_cost, work_bind_cost, work_bind_result, work_pure_result] <;> omega
      | ok s =>
        dsimp only
        split
        · refine ⟨?_, ?_⟩ <;> simp [work_pure_cost, work_bind_cost, work_bind_result, work_pure_result] <;> omega
        · split
          · refine ⟨?_, ?_⟩ <;> simp [work_pure_cost, work_bind_cost, work_bind_result, work_pure_result] <;> omega
          · obtain ⟨same, cost⟩ := ih (off + s.chunk.length) s.rest (s.value :: acc) (spent + 12)
            have split := congrArg List.length s.split
            have some' : 0 < s.chunk.length := List.length_pos_iff.mpr (encodes_nonempty s.encodes)
            simp only [List.length_append, List.length_cons] at split cost
            simp only [Nat.add_zero, List.length_cons]
            exact ⟨same, by omega⟩

@[simp] theorem checkSourceWork_result (bytes : List UInt8) :
    (checkSourceWork bytes).result = checkSource bytes := by
  simp only [checkSourceWork, work_bind_result, (decodeLoopWork_eq ..).1, lengthWork_result]
  rfl

theorem checkSourceWork_cost (bytes : List UInt8) : (checkSourceWork bytes).cost ≤ 14 * bytes.length := by
  have scan := (decodeLoopWork_eq true bytes.length 0 bytes [] 0).2
  simp only [checkSourceWork, work_bind_cost, lengthWork_cost, lengthWork_result, List.length_nil] at *
  omega

/-! ## Token classes -/

private def scanIdentLoop : List Nat → List Nat → Nat → WorkM (List Nat × List Nat)
  | [], acc, spent => do
    WorkM.charge spent
    return (← WorkM.reverse acc, [])
  | c :: cs, acc, spent =>
    if IdentContinue c then scanIdentLoop cs (c :: acc) (spent + 1)
    else do
      WorkM.charge (spent + 1)
      return (← WorkM.reverse acc, c :: cs)

@[inline] def scanIdentBodyWork (cs : List Nat) : WorkM (List Nat × List Nat) := scanIdentLoop cs [] 0

private theorem scanIdentLoop_eq (cs acc : List Nat) (spent : Nat) :
    (scanIdentLoop cs acc spent).result = (acc.reverse ++ (scanIdentBody cs).1, (scanIdentBody cs).2) ∧
      (scanIdentLoop cs acc spent).cost ≤ spent + acc.length + 2 * (scanIdentBody cs).1.length + 1 := by
  induction cs generalizing acc spent with
  | nil =>
    simp [scanIdentLoop, scanIdentBody, work_bind_result, work_bind_cost, work_pure_result, work_pure_cost]
  | cons c cs ih =>
    simp only [scanIdentLoop, scanIdentBody]
    split
    · obtain ⟨same, cost⟩ := ih (c :: acc) (spent + 1)
      refine ⟨by simp [same], ?_⟩
      simp only [List.length_cons] at *
      omega
    · simp only [work_bind_result, work_bind_cost, work_pure_result, work_pure_cost, WorkM.reverse_result,
        WorkM.reverse_cost, WorkM.charge_cost, List.append_nil, List.length_nil]
      exact ⟨trivial, by omega⟩

@[simp] theorem scanIdentBodyWork_result (cs : List Nat) :
    (scanIdentBodyWork cs).result = scanIdentBody cs := by
  simp [scanIdentBodyWork, (scanIdentLoop_eq cs [] 0).1]

theorem scanIdentBodyWork_cost (cs : List Nat) :
    (scanIdentBodyWork cs).cost ≤ 2 * (scanIdentBody cs).1.length + 1 := by
  have cost := (scanIdentLoop_eq cs [] 0).2
  simpa [scanIdentBodyWork] using cost

@[inline] def identifierWork : List Nat → WorkM (Option (List Nat × List Nat))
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

/-- A push writes the character's bytes; growing the text, which doubles its buffer, moves no more than twice
its bytes in all. -/
private def textLoop : List Nat → String → Nat → WorkM String
  | [], acc, spent => do
    WorkM.charge spent
    return acc
  | c :: cs, acc, spent =>
    let char := Char.ofNat c
    textLoop cs (acc.push char) (spent + 1 + 3 * char.utf8Size)

@[inline] def scalarTextWork (cs : List Nat) : WorkM String := textLoop cs "" 0

private theorem textLoop_eq (cs : List Nat) (acc : String) (spent : Nat) :
    (textLoop cs acc spent).result = acc ++ scalarText cs ∧
      (textLoop cs acc spent).cost ≤ spent + 13 * cs.length := by
  induction cs generalizing acc spent with
  | nil => simp [textLoop, scalarText, work_bind_result, work_bind_cost, work_pure_result, work_pure_cost]
  | cons c cs ih =>
    obtain ⟨same, cost⟩ := ih (acc.push (Char.ofNat c)) (spent + 1 + 3 * (Char.ofNat c).utf8Size)
    have small := (Char.ofNat c).utf8Size_le_four
    refine ⟨?_, by simp only [textLoop, List.length_cons]; omega⟩
    refine same.trans ?_
    simp only [scalarText, List.map_cons, String.ofList_cons, String.push_eq_append, String.append_assoc]

@[simp] theorem scalarTextWork_result (cs : List Nat) : (scalarTextWork cs).result = scalarText cs := by
  simp [scalarTextWork, (textLoop_eq cs "" 0).1]

theorem scalarTextWork_cost (cs : List Nat) : (scalarTextWork cs).cost ≤ 13 * cs.length := by
  have cost := (textLoop_eq cs "" 0).2
  simpa [scalarTextWork] using cost

/-- No spelling of the token catalogs is longer, in bytes. -/
def catalogWidth : Nat := 8

/-- The end of a search that found `entry`. Kept out of the loop, so the loop only reads the catalog: built in
the loop, its answer would reuse the catalog's cells, and the catalog would be copied for each search. -/
@[noinline] private def lookupFound {α : Type} (entry : String × α) (spent : Nat) : WorkM (Option (String × α)) := do
  WorkM.charge spent
  return some entry

private def lookupLoop {α : Type} (name : String) :
    List (String × α) → Nat → WorkM (Option (String × α))
  | [], spent => do
    WorkM.charge spent
    return none
  | entry :: rest, spent =>
    if entry.1 == name then lookupFound entry (spent + (catalogWidth + 1))
    else lookupLoop name rest (spent + (catalogWidth + 1))

/-- Look a spelling up in a catalog, paying for each entry visited and its bytes compared. -/
@[inline] def lookupWork {α : Type} (name : String) (table : List (String × α)) : WorkM (Option (String × α)) :=
  lookupLoop name table 0

private theorem lookupLoop_eq {α : Type} (name : String) (table : List (String × α)) (spent : Nat) :
    (lookupLoop name table spent).result = table.find? (fun entry => entry.1 == name) ∧
      (lookupLoop name table spent).cost ≤ spent + 9 * table.length := by
  induction table generalizing spent with
  | nil => exact ⟨rfl, Nat.le_refl _⟩
  | cons entry rest ih =>
    obtain ⟨same, cost⟩ := ih (spent + (catalogWidth + 1))
    have width : catalogWidth = 8 := rfl
    simp only [lookupLoop, List.find?_cons, List.length_cons]
    cases entry.1 == name with
    | true => exact ⟨rfl, by simp only [↓reduceIte, lookupFound, work_bind_cost, WorkM.charge_cost, work_pure_cost]; omega⟩
    | false => exact ⟨same, by simp only [Bool.false_eq_true, ↓reduceIte]; omega⟩

@[simp] theorem lookupWork_result {α : Type} (name : String) (table : List (String × α)) :
    (lookupWork name table).result = table.find? fun entry => entry.1 == name := (lookupLoop_eq name table 0).1

theorem catalogWidth_covers : ∀ entry ∈ wordTokens ++ punctuation, entry.1.utf8ByteSize ≤ catalogWidth := by
  decide

theorem lookupWork_cost {α : Type} (name : String) (table : List (String × α)) :
    (lookupWork name table).cost ≤ 9 * table.length := by
  simpa [lookupWork] using (lookupLoop_eq name table 0).2

@[inline] def wordValueWork (name : String) : WorkM TokenValue := do
  let ⟨found, same⟩ ← (lookupWork name wordTokens).attach
  return match found, same with
  | none, _ => .name name
  | some entry, same => .fixed entry.2 ((show ∀ e ∈ wordTokens, e.2.IsFixed by decide)
      entry (List.mem_of_find?_eq_some ((lookupWork_result name wordTokens).symm.trans same)))

@[simp] theorem wordValueWork_result (name : String) : (wordValueWork name).result = wordValue name := by
  simp only [wordValueWork, work_bind_result, WorkM.attach, work_pure_result]
  unfold wordValue
  split <;> split <;> simp_all

private def digitsLoop (radix : Radix) :
    Nat → List Nat → List Nat → Nat → WorkM (Option (List Nat × List Nat))
  | _, [], acc, spent => do
    WorkM.charge spent
    return some (← WorkM.reverse acc, [])
  | budget, c :: cs, acc, spent =>
    if BaseDigit radix c then
      match budget with
      | 0 => do
        WorkM.charge (spent + 1)
        return none
      | budget + 1 => digitsLoop radix budget cs (c :: acc) (spent + 1)
    else do
      WorkM.charge (spent + 1)
      return some (← WorkM.reverse acc, c :: cs)

def boundedDigitsWork (radix : Radix) (budget : Nat) (input : List Nat) :
    WorkM (Option (List Nat × List Nat)) := digitsLoop radix budget input [] 0

/-- What the digit scan may cost: two units for each digit and one for the scalar after them, and for a
run over the budget one for each scalar of the input. -/
def digitUnits (length : Nat) : Option (List Nat × List Nat) → Nat
  | some out => 2 * out.1.length + 1
  | none => length

private theorem digitsLoop_eq (radix : Radix) (budget : Nat) (input acc : List Nat) (spent : Nat) :
    (digitsLoop radix budget input acc spent).result =
        (boundedDigits radix budget input).map (fun out => (acc.reverse ++ out.1, out.2)) ∧
      (digitsLoop radix budget input acc spent).cost ≤
        spent + (if (boundedDigits radix budget input).isSome then acc.length else 0) +
          digitUnits input.length (boundedDigits radix budget input) := by
  induction input generalizing budget acc spent with
  | nil =>
    cases budget <;>
      simp [digitsLoop, boundedDigits, digitUnits, work_bind_result, work_bind_cost, work_pure_result,
        work_pure_cost]
  | cons c cs ih =>
    cases budget with
    | zero =>
      simp only [digitsLoop, boundedDigits]
      split
      · exact ⟨rfl, by
          simp only [digitUnits, work_bind_cost, work_pure_cost, WorkM.charge_cost, List.length_cons]; omega⟩
      · simp [digitUnits, work_bind_result, work_bind_cost, work_pure_result, work_pure_cost]
        omega
    | succ budget =>
      simp only [digitsLoop, boundedDigits]
      split
      · obtain ⟨same, cost⟩ := ih budget (c :: acc) (spent + 1)
        rw [same]
        refine ⟨by cases boundedDigits radix budget cs <;> simp, Nat.le_trans cost ?_⟩
        cases boundedDigits radix budget cs <;> simp [digitUnits] <;> omega
      · simp [digitUnits, work_bind_result, work_bind_cost, work_pure_result, work_pure_cost]
        omega

@[simp] theorem boundedDigitsWork_result (radix : Radix) (budget : Nat) (input : List Nat) :
    (boundedDigitsWork radix budget input).result = boundedDigits radix budget input := by
  rw [boundedDigitsWork, (digitsLoop_eq radix budget input [] 0).1]
  cases boundedDigits radix budget input <;> rfl

theorem boundedDigitsWork_cost (radix : Radix) (budget : Nat) (input : List Nat) :
    (boundedDigitsWork radix budget input).cost ≤
      digitUnits input.length (boundedDigits radix budget input) := by
  simpa [boundedDigitsWork] using (digitsLoop_eq radix budget input [] 0).2

/-- `front ++ tail`: `front` is reversed, then each cell is put before `tail`. -/
def appendWork {α : Type} (front tail : List α) : WorkM (List α) := do
  let reversed ← WorkM.reverse front
  foldlWork (fun acc a => a :: acc) tail reversed

@[simp] theorem appendWork_result {α : Type} (front tail : List α) :
    (appendWork front tail).result = front ++ tail := by
  simp [appendWork, work_bind_result]

@[simp] theorem appendWork_cost {α : Type} (front tail : List α) :
    (appendWork front tail).cost = 2 * front.length := by
  simp only [appendWork, work_bind_cost, WorkM.reverse_cost, WorkM.reverse_result, foldlWork_cost,
    List.length_reverse]
  omega

/-- Nine comparisons with a constant of at most three scalars: no more than four cells each. -/
@[inline] def decodeSuffixWork (suffix : List Nat) : WorkM (Option (Option ConcreteSpec.IntTy)) := do
  WorkM.charge 36
  return decodeSuffix suffix

def positionalValueWork (radix : Radix) (digits : List Nat) : WorkM Nat :=
  foldlWork (fun value c => value * radix.base +
    (if 97 ≤ c ∧ c ≤ 102 then c - 97 + 10 else c - 48)) 0 digits

@[simp] theorem positionalValueWork_result (radix : Radix) (digits : List Nat) :
    (positionalValueWork radix digits).result = positionalValue radix digits := by
  simp [positionalValueWork, positionalValue]

@[inline] def finishIntegerDigitsWork (radix : Radix) (digitOut : List Nat × List Nat) :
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
        let body ← appendWork digits suffixOut.1
        let lexeme ← appendWork radix.basePrefix body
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
        simp only [work_bind_result, work_pure_result, positionalValueWork_result, appendWork_result,
          List.append_assoc]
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

/-- Whether the first cells are both there and differ: one test, which ends most trials. -/
private def headsDiffer : List Nat → List Nat → Bool
  | a :: _, b :: _ => a != b
  | _, _ => false

/-- Try every spelling of the table, keeping the longest so far, the later of two as long. -/
private def matchLoop (input : List Nat) : List (List Nat) → Option (List Nat × List Nat) → Nat →
    WorkM (Option (List Nat × List Nat))
  | [], best, spent => do
    WorkM.charge spent
    return best
  | token :: table, best, spent =>
    if headsDiffer token input then matchLoop input table best (spent + 2)
    else
      WorkM.thread (spent + 2) (prefixRestWork token input) fun trial spent =>
        match trial, token with
        | none, _ | some _, [] => matchLoop input table best spent
        | some rest, _ :: _ =>
          match best with
          | none => matchLoop input table (some (token, rest)) spent
          | some other =>
            WorkM.thread spent (lengthWork token) fun mine spent =>
              WorkM.thread spent (lengthWork other.1) fun width spent =>
                matchLoop input table (if mine < width then some other else some (token, rest)) spent

@[inline] def longestMatchAuxWork (input : List Nat) (table : List (List Nat)) :
    WorkM (Option (List Nat × List Nat)) := matchLoop input table none 0

/-- The longer of two matches, the later one when they are as long. -/
private def longer : Option (List Nat × List Nat) → Option (List Nat × List Nat) → Option (List Nat × List Nat)
  | none, later => later
  | some first, none => some first
  | some first, some later => if later.1.length < first.1.length then some first else some later

private theorem longer_assoc (a b c : Option (List Nat × List Nat)) :
    longer (longer a b) c = longer a (longer b c) := by
  cases a with
  | none => rfl
  | some a =>
    cases b with
    | none => rfl
    | some b =>
      cases c with
      | none => by_cases ab : b.1.length < a.1.length <;> simp [longer, ab]
      | some c =>
        by_cases ab : b.1.length < a.1.length <;> by_cases bc : c.1.length < b.1.length <;>
          by_cases ac : c.1.length < a.1.length <;> simp [longer, ab, bc, ac] <;> omega

private theorem matchLoop_eq {widest : Nat} (input : List Nat) (table : List (List Nat))
    (bounded : ∀ token ∈ table, token.length ≤ widest) (best : Option (List Nat × List Nat))
    (short : ∀ found, best = some found → found.1.length ≤ widest) (spent : Nat) :
    (matchLoop input table best spent).result = longer best (longestMatchAux input table) ∧
      (matchLoop input table best spent).cost ≤ spent + (3 * widest + 2) * table.length := by
  induction table generalizing best spent with
  | nil => cases best <;> exact ⟨rfl, Nat.le_refl _⟩
  | cons token table ih =>
    have tail : ∀ other ∈ table, other.length ≤ widest :=
      fun other member => bounded other (List.mem_cons_of_mem _ member)
    have head := bounded token List.mem_cons_self
    have trial := prefixRestWork_cost token input
    have skip (spent' : Nat) (few : spent' ≤ spent + 2 + widest)
        (none' : longestMatchAux input (token :: table) = longestMatchAux input table) :
        (matchLoop input table best spent').result = longer best (longestMatchAux input (token :: table)) ∧
          (matchLoop input table best spent').cost ≤ spent + (3 * widest + 2) * (token :: table).length := by
      obtain ⟨same, cost⟩ := ih tail best short spent'
      refine ⟨same.trans (by rw [none']), ?_⟩
      simp only [List.length_cons, Nat.mul_succ]
      omega
    simp only [matchLoop]
    split
    · rename_i differ
      refine skip _ (by omega) ?_
      cases token with
      | nil => cases differ
      | cons a token =>
        cases input with
        | nil => cases differ
        | cons b input =>
          have other : a ≠ b := by simpa [headsDiffer] using differ
          simp [longestMatchAux, prefixRest, other]
    · simp only [WorkM.thread_eq, prefixRestWork_result]
      split
      · rename_i absent
        exact skip _ (by omega) (by simp [longestMatchAux, absent])
      · rename_i found
        exact skip _ (by omega) (by simp [longestMatchAux, found])
      · rename_i _ _ rest a token _ found
        have first : longestMatchAux input ((a :: token) :: table) =
            longer (some (a :: token, rest)) (longestMatchAux input table) := by
          simp only [longestMatchAux, found]
          cases longestMatchAux input table <;> simp [longer]
        have keep (next : Option (List Nat × List Nat)) (short' : ∀ found, next = some found → found.1.length ≤ widest)
            (picked : next = longer best (some (a :: token, rest))) (spent' : Nat)
            (few : spent' ≤ spent + 2 + 3 * widest) :
            (matchLoop input table next spent').result = longer best (longestMatchAux input ((a :: token) :: table)) ∧
              (matchLoop input table next spent').cost ≤
                spent + (3 * widest + 2) * ((a :: token) :: table).length := by
          obtain ⟨same, cost⟩ := ih tail next short' spent'
          refine ⟨same.trans (by rw [first, picked, longer_assoc]), ?_⟩
          simp only [List.length_cons, Nat.mul_succ] at *
          omega
        cases best with
        | none => exact keep _ (fun _ same => by cases same; exact head) rfl _ (by omega)
        | some other =>
          have small := short other rfl
          simp only [lengthWork_result, lengthWork_cost]
          refine keep _ ?_ rfl _ (by omega)
          intro found same
          simp only [longer] at same
          split at same <;> cases same
          · exact small
          · exact head

@[simp] theorem longestMatchAuxWork_result (input : List Nat) (table : List (List Nat)) :
    (longestMatchAuxWork input table).result = longestMatchAux input table := by
  obtain ⟨_, widths⟩ : ∃ widest, ∀ token ∈ table, token.length ≤ widest := by
    induction table with
    | nil => exact ⟨0, nofun⟩
    | cons token table ih =>
      obtain ⟨widest, rest⟩ := ih
      refine ⟨token.length + widest, fun other member => ?_⟩
      rcases List.mem_cons.mp member with rfl | member
      · exact Nat.le_add_right _ _
      · exact Nat.le_trans (rest other member) (Nat.le_add_left _ _)
  exact (matchLoop_eq input table widths none nofun 0).1

theorem longestMatchAuxWork_cost {widest : Nat} (input : List Nat) (table : List (List Nat))
    (bounded : ∀ token ∈ table, token.length ≤ widest) :
    (longestMatchAuxWork input table).cost ≤ (3 * widest + 2) * table.length := by
  simpa [longestMatchAuxWork] using (matchLoop_eq input table bounded none nofun 0).2

/-- `punctuationToken`: the longest match, then the spelling's text looked up in the catalog. -/
@[inline] def punctuationTokenWork (input : List Nat) : WorkM (Option (TokenValue × List Nat × List Nat)) := do
  match ← longestMatchAuxWork input punctuationScalars with
  | none => return none
  | some (lexeme, rest) =>
    let text ← scalarTextWork lexeme
    let ⟨found, same⟩ ← (lookupWork text punctuation).attach
    return match found, same with
    | none, _ => none
    | some entry, same => some (.fixed entry.2 (punctuation_fixed
        (List.mem_of_find?_eq_some ((lookupWork_result text punctuation).symm.trans same))), lexeme, rest)

private theorem find_attach {α : Type} (p : α → Bool) (cells : List α) :
    (cells.attach.find? fun a => p a.val).map Subtype.val = cells.find? p := by
  have all (held : List {a // a ∈ cells}) :
      (held.find? fun a => p a.val).map Subtype.val = (held.map Subtype.val).find? p := by
    rw [List.find?_map]; rfl
  rw [all, List.attach_map_subtype_val]

@[simp] theorem punctuationTokenWork_result (input : List Nat) :
    (punctuationTokenWork input).result = punctuationToken input := by
  simp only [punctuationTokenWork, punctuationToken, longestMatch, work_bind_result,
    longestMatchAuxWork_result]
  cases longestMatchAux input punctuationScalars with
  | none => rfl
  | some pair =>
    have found := find_attach (fun entry => entry.1 == scalarText pair.1) punctuation
    simp only [work_bind_result, work_pure_result, WorkM.attach, scalarTextWork_result]
    simp only [bind, Option.bind]
    cases looked : punctuation.attach.find? fun entry => entry.val.1 == scalarText pair.1 with
    | none =>
      rw [looked] at found
      split
      · rfl
      · rename_i entry same _
        rw [lookupWork_result, ← found] at same
        cases same
    | some entry =>
      rw [looked] at found
      split
      · rename_i same _
        rw [lookupWork_result, ← found] at same
        cases same
      · rename_i entry' same _
        rw [lookupWork_result, ← found] at same
        cases same
        rfl

/-- The consumed (`raw`) and decoded (`acc`) scalars so far, both reversed, and the number consumed. -/
private def stringLoop : List Nat → List Nat → List Nat → Nat → Nat →
    WorkM (Except (StringError × Nat) (List Nat × List Nat × List Nat))
  | [], _, _, consumed, spent => do
    WorkM.charge (spent + 1)
    return .error (.unterminated, consumed)
  | 34 :: rest, raw, acc, _, spent => do
    WorkM.charge (spent + 1)
    let taken ← WorkM.reverse (34 :: raw)
    let decoded ← WorkM.reverse acc
    return .ok (taken, decoded, rest)
  | 92 :: escaped :: input, raw, acc, consumed, spent =>
    match decodeEscape escaped with
    | some decoded => stringLoop input (escaped :: 92 :: raw) (decoded :: acc) (consumed + 2) (spent + 2)
    | none => do
      WorkM.charge (spent + 2)
      return .error (.invalidEscape escaped, consumed + 1)
  | 92 :: [], _, _, consumed, spent => do
    WorkM.charge (spent + 2)
    return .error (.unterminated, consumed + 1)
  | c :: input, raw, acc, consumed, spent =>
    if ForbiddenRaw c then do
      WorkM.charge (spent + 1)
      return .error (.rawForbidden c, consumed)
    else stringLoop input (c :: raw) (c :: acc) (consumed + 1) (spent + 1)

@[inline] def stringBodyWork (cs : List Nat) : WorkM (Except (StringError × Nat) (List Nat × List Nat × List Nat)) :=
  stringLoop cs [] [] 0 0

/-- What the loop returns from its accumulators: the body's scan after them, or its refusal's offset past
the consumed scalars. -/
private def stringShift (raw acc : List Nat) (consumed : Nat) :
    Except (StringError × Nat) (List Nat × List Nat × List Nat) →
    Except (StringError × Nat) (List Nat × List Nat × List Nat)
  | .error (reason, offset) => .error (reason, consumed + offset)
  | .ok (taken, decoded, rest) => .ok (raw.reverse ++ taken, acc.reverse ++ decoded, rest)

/-- What a string scan of `length` scalars may cost: three units for each scalar it consumes, and for a
refusal one for each scalar of the input, which is never reversed. -/
def stringScanUnits (length : Nat) : Except (StringError × Nat) (List Nat × List Nat × List Nat) → Nat
  | .ok out => 3 * out.1.length
  | .error _ => length + 2

/-- The scalars a loop's accumulators hold are reversed only when the scan succeeds. -/
private def heldUnits (held : Nat) : Except (StringError × Nat) (List Nat × List Nat × List Nat) → Nat
  | .ok _ => held
  | .error _ => 0

private theorem stringStep (raw acc raw' : List Nat) (c consumed length spent cost : Nat)
    (some' : 1 ≤ raw'.length) (scanned : Except (StringError × Nat) (List Nat × List Nat × List Nat))
    (small : cost ≤ spent + raw'.length + heldUnits (raw'.length + raw.length + (acc.length + 1)) scanned +
      stringScanUnits length scanned) :
    stringShift (raw'.reverse ++ raw) (c :: acc) (consumed + raw'.length) scanned =
        stringShift raw acc consumed (stringPrepend raw' c scanned) ∧
      cost ≤ spent + heldUnits (raw.length + acc.length) (stringPrepend raw' c scanned) +
        stringScanUnits (raw'.length + length) (stringPrepend raw' c scanned) := by
  cases scanned with
  | error e =>
    simp only [heldUnits, stringScanUnits, stringShift, stringPrepend, Nat.add_assoc] at *
    exact ⟨trivial, by omega⟩
  | ok out =>
    simp only [heldUnits, stringScanUnits, stringShift, stringPrepend, List.length_append] at *
    exact ⟨by simp, by omega⟩

private theorem stringLoop_eq (cs raw acc : List Nat) (consumed spent : Nat) :
    (stringLoop cs raw acc consumed spent).result = stringShift raw acc consumed (stringBody cs) ∧
      (stringLoop cs raw acc consumed spent).cost ≤
        spent + heldUnits (raw.length + acc.length) (stringBody cs) + stringScanUnits cs.length (stringBody cs) := by
  induction cs using stringBody.induct generalizing raw acc consumed spent with
  | case1 | case5 =>
    simp [stringLoop, stringBody, stringShift, heldUnits, stringScanUnits, work_bind_result, work_bind_cost,
      work_pure_result, work_pure_cost]
  | case2 rest =>
    simp only [stringLoop, stringBody, stringShift, heldUnits, stringScanUnits, work_bind_result, work_bind_cost,
      work_pure_result, work_pure_cost, WorkM.reverse_result, WorkM.reverse_cost, WorkM.charge_cost,
      List.reverse_cons, List.append_nil, List.length_cons, List.length_nil]
    exact ⟨trivial, by omega⟩
  | case3 escaped input decoded found ih =>
    obtain ⟨same, cost⟩ := ih (escaped :: 92 :: raw) (decoded :: acc) (consumed + 2) (spent + 2)
    obtain ⟨shifted, small⟩ := stringStep raw acc [92, escaped] decoded consumed input.length spent _
      (Nat.succ_pos _) (stringBody input) (Nat.le_trans cost (by
        cases stringBody input <;> simp only [heldUnits, List.length_cons, List.length_nil] <;> omega))
    simp only [stringLoop, stringBody, found]
    refine ⟨same.trans shifted, Nat.le_trans small (Nat.le_of_eq ?_)⟩
    rw [show [92, escaped].length + input.length = (92 :: escaped :: input).length by simp; omega]
  | case4 escaped input absent =>
    simp only [stringLoop, stringBody, absent, stringShift, heldUnits, stringScanUnits, work_bind_result,
      work_bind_cost, work_pure_result, work_pure_cost, WorkM.charge_cost]
    exact ⟨trivial, by omega⟩
  | case6 c input notQuote notEscape notEnd forbidden =>
    have unfolded : stringLoop (c :: input) raw acc consumed spent =
        (do WorkM.charge (spent + 1); return .error (.rawForbidden c, consumed)) := by
      cases input <;> simp [stringLoop, forbidden]
    have refused : stringBody (c :: input) = .error (.rawForbidden c, 0) := by
      cases input <;> simp [stringBody, forbidden]
    rw [unfolded, refused]
    exact ⟨rfl, by
      simp only [heldUnits, stringScanUnits, work_bind_cost, work_pure_cost, WorkM.charge_cost]; omega⟩
  | case7 c input notQuote notEscape notEnd allowed ih =>
    have unfolded : stringLoop (c :: input) raw acc consumed spent =
        stringLoop input (c :: raw) (c :: acc) (consumed + 1) (spent + 1) := by
      cases input <;> simp [stringLoop, allowed]
    have scanned : stringBody (c :: input) = stringPrepend [c] c (stringBody input) := by
      cases input <;> simp [stringBody, allowed]
    obtain ⟨same, cost⟩ := ih (c :: raw) (c :: acc) (consumed + 1) (spent + 1)
    obtain ⟨shifted, small⟩ := stringStep raw acc [c] c consumed input.length spent _
      (Nat.succ_pos _) (stringBody input) (Nat.le_trans cost (by
        cases stringBody input <;> simp only [heldUnits, List.length_cons, List.length_nil] <;> omega))
    rw [unfolded, scanned]
    refine ⟨same.trans shifted, Nat.le_trans small (Nat.le_of_eq ?_)⟩
    rw [show [c].length + input.length = (c :: input).length by simp; omega]

@[simp] theorem stringBodyWork_result (cs : List Nat) : (stringBodyWork cs).result = stringBody cs := by
  rw [stringBodyWork, (stringLoop_eq cs [] [] 0 0).1]
  cases stringBody cs with
  | error => simp [stringShift]
  | ok => simp [stringShift]

theorem stringBodyWork_cost (cs : List Nat) :
    (stringBodyWork cs).cost ≤ stringScanUnits cs.length (stringBody cs) := by
  have cost := (stringLoop_eq cs [] [] 0 0).2
  unfold stringBodyWork
  refine Nat.le_trans cost ?_
  cases stringBody cs <;> simp [heldUnits]

/-- `byteLiteral` looks at no more than four scalars and six escapes, and builds at most four cells. -/
@[inline] def byteLiteralWork (cs : List Nat) : WorkM (Except ByteError (Option (List Nat × Nat × List Nat))) := do
  WorkM.charge 14
  return byteLiteral cs

@[inline] def labelWork : List Nat → WorkM (Option (List Nat × List Nat))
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
  let (start, rest) ← foldTakeWork Position.advance offset pos input
  let (stop, _) ← foldTakeWork Position.advance width start rest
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
@[inline] def consumedSpell : StringSpelling := fun _ taken _ => do
  WorkM.charge 1
  return 34 :: taken

/-- The string arm before ISS-0200: two walks to the end of the file for each literal. -/
def rescanSpell : StringSpelling := fun input _ rest => do
  let whole ← lengthWork input
  let left ← lengthWork rest
  let (spelling, _) ← foldTakeWork (fun acc c => c :: acc) (whole - left) [] input
  WorkM.reverse spelling

/-- The number at the front of the input, if there is one, or the refusal of a malformed one. -/
def numberWork (fileId : ConcreteSpec.Core.FileId) (input : List Nat) (pos : Position) :
    WorkM (Except Refusal (Option IntegerToken)) := do
  WorkM.charge 2
  let (radix, digitInput) := splitRadix input
  match ← boundedDigitsWork radix integerDigitLimit digitInput with
  | none => return .error (← digitRunFailureWork fileId pos input radix digitInput integerDigitLimit)
  | some digits =>
  match ← finishIntegerDigitsWork radix digits with
  | .ok found => return .ok found
  | .error reason => return .error (← integerFailureWork fileId pos input radix digits.1 reason)

/-- Every number starts with a decimal digit, its radix prefix included. -/
def numeral : List Nat → Bool
  | c :: _ => 48 ≤ c && c ≤ 57
  | [] => false

private theorem not_numeral {input : List Nat} (other : numeral input = false) :
    boundedDigits (splitRadix input).1 integerDigitLimit (splitRadix input).2 = some ([], input) ∧
      finishIntegerDigits (splitRadix input).1 ([], input) = .ok none := by
  have decimal : splitRadix input = (.decimal, input) := by
    unfold splitRadix
    split <;> first | rfl | cases other
  rw [decimal]
  cases input with
  | nil => exact ⟨rfl, rfl⟩
  | cons c cs =>
    have outside : ¬ BaseDigit .decimal c := by simpa [numeral, BaseDigit] using other
    exact ⟨by unfold boundedDigits; exact ite_eq_right outside, rfl⟩

/-- `numberWork`, run only where a number can start. -/
@[inline] def leadingNumberWork (fileId : ConcreteSpec.Core.FileId) (input : List Nat) (pos : Position) :
    WorkM (Except Refusal (Option IntegerToken)) :=
  if numeral input then numberWork fileId input pos else pure (.ok none)

@[simp] theorem leadingNumberWork_result (fileId : ConcreteSpec.Core.FileId) (input : List Nat)
    (pos : Position) : (leadingNumberWork fileId input pos).result = (numberWork fileId input pos).result := by
  unfold leadingNumberWork
  split
  · rfl
  · rename_i other
    obtain ⟨digits, finished⟩ := not_numeral (Bool.eq_false_iff.mpr other)
    simp only [numberWork, work_bind_result, boundedDigitsWork_result, digits,
      finishIntegerDigitsWork_result, finished, work_pure_result]

theorem leadingNumberWork_cost (fileId : ConcreteSpec.Core.FileId) (input : List Nat) (pos : Position) :
    (leadingNumberWork fileId input pos).cost ≤ (numberWork fileId input pos).cost := by
  unfold leadingNumberWork
  split
  · exact Nat.le_refl _
  · exact Nat.zero_le _

@[inline] def nextTokenWork (spell : StringSpelling) (fileId : ConcreteSpec.Core.FileId) (input : List Nat)
    (pos : Position) : WorkM (Except Refusal (LosslessValue × List Nat × List Nat)) := do
  match ← identifierWork input with
  | some (name, rest) =>
    let text ← scalarTextWork name
    let value ← wordValueWork text
    return .ok (.parsed value, name, rest)
  | none =>
  WorkM.charge 2
  match ← leadingNumberWork fileId input pos with
  | .error refusal => return .error refusal
  | .ok (some i) =>
    return .ok (.parsed (.integer i.value (splitRadix input).1 i.suffix), i.lexeme, i.rest)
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
  simp only [rescanSpell, work_bind_result, lengthWork_result, foldTakeWork_result,
    WorkM.reverse_result, List.foldl_flip_cons_eq_append', List.append_nil, List.reverse_reverse]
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
    simp only [work_bind_result, leadingNumberWork_result]
    simp only [numberWork, work_bind_result, boundedDigitsWork_result]
    cases boundedDigits (splitRadix input).1 integerDigitLimit (splitRadix input).2 with
    | none => exact congrArg Except.error (digitRunFailureWork_result ..)
    | some digits =>
      simp only [work_bind_result, finishIntegerDigitsWork_result]
      cases finishIntegerDigits (splitRadix input).1 digits with
      | error reason => exact congrArg Except.error (integerFailureWork_result ..)
      | ok found =>
        simp only [work_pure_result]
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

/-- The production loop over the source. Four units for each step: its tests, its position and its piece. -/
@[specialize] def tokensLoop (spell : StringSpelling) (fileId : ConcreteSpec.Core.FileId) :
    Nat → List Nat → Position → Bool → List Piece → Nat → WorkM (Except Refusal (List Piece))
  | _, [], _, _, acc, spent => do
    WorkM.charge spent
    return .ok (← WorkM.reverse acc)
  | 0, _ :: _, _, _, _, spent => do
    WorkM.charge spent
    return .error (.internal "lexer exhausted its progress bound")
  | fuel + 1, c :: cs, pos, comment, acc, spent =>
    if comment && c != 10 && c != 13 then
      if decide (CommentRaw c) then
        let stop := pos.advance c
        tokensLoop spell fileId fuel cs stop true (extendComment fileId pos stop acc) (spent + 4)
      else do
        WorkM.charge (spent + 4)
        return .error (lexFailure fileId pos (c :: cs) .comment)
    else if whitespace? c then
      let stop := pos.advance c
      tokensLoop spell fileId fuel cs stop false (recordSpace fileId pos stop acc) (spent + 4)
    else
      match c :: cs with
      | 47 :: 47 :: rest =>
        let stop := (pos.advance 47).advance 47
        tokensLoop spell fileId fuel rest stop true (.lineComment (pos.span stop fileId) :: acc) (spent + 4)
      | input =>
        WorkM.thread (spent + 4) (nextTokenWork spell fileId input pos) fun token spent =>
          match token with
          | .error refusal => do
            WorkM.charge spent
            return .error refusal
          | .ok (value, lexeme, rest) =>
            WorkM.thread spent (foldlWork Position.advance pos lexeme) fun stop spent =>
              tokensLoop spell fileId fuel rest stop false (.token value (pos.span stop fileId) :: acc) spent

theorem tokensLoop_result {spell : StringSpelling} (exact' : spell.Exact)
    (fileId : ConcreteSpec.Core.FileId) (fuel : Nat) (input : List Nat) (pos : Position)
    (comment : Bool) (acc : List Piece) (spent : Nat) :
    (tokensLoop spell fileId fuel input pos comment acc spent).result =
      tokens fileId fuel input pos comment acc := by
  induction fuel generalizing input pos comment acc spent with
  | zero => cases input <;> simp [tokensLoop, tokens, work_bind_result, work_pure_result]
  | succ fuel ih =>
    cases input with
    | nil => simp [tokensLoop, tokens, work_bind_result, work_pure_result]
    | cons c cs =>
      simp only [tokensLoop, tokens]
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
          · simp only [WorkM.thread_eq, nextTokenWork_result exact']
            cases nextToken fileId (c :: cs) pos with
            | error => rfl
            | ok triple =>
              obtain ⟨value, lexeme, rest⟩ := triple
              simp only [foldlWork_result, ih]
              rfl

/-- `encodingFailure` from the list the decoder read. -/
def encodingFailureWork (bytes : List UInt8) (fileId : ConcreteSpec.Core.FileId) (error : DecodeError) :
    WorkM Refusal := do
  let advance := fun (p : Position) (b : UInt8) => p.advanceByte b.toNat
  let (pos, after) ← foldTakeWork advance error.offset {} bytes
  let (stop, _) ← foldTakeWork advance (encodingWidth error.reason) pos after
  return .source (.lexical (.encoding error.reason) (pos.span stop fileId))

@[simp] theorem encodingFailureWork_result (src : ByteArray) (fileId : ConcreteSpec.Core.FileId)
    (error : DecodeError) :
    (encodingFailureWork src.data.toList fileId error).result = encodingFailure src fileId error := by
  simp [encodingFailureWork, encodingFailure, work_bind_result, work_pure_result]

/-- `lexLossless` with its charge, given the source's bytes as a list. -/
def lexLosslessWork (spell : StringSpelling) (exact' : spell.Exact) (src : ByteArray) (bytes : List UInt8)
    (listed : src.data.toList = bytes) (fileId : ConcreteSpec.Core.FileId) :
    WorkM (Except Refusal LosslessStream) := do
  match ← (checkSourceWork bytes).attach with
  | ⟨.error e, _⟩ => return .error (← encodingFailureWork bytes fileId e)
  | ⟨.ok cs, decoded⟩ =>
    let ⟨fuel, counted⟩ ← (lengthWork cs).attach
    match ← (tokensLoop spell fileId fuel cs {} false [] 0).attach with
    | ⟨.error e, _⟩ => return .error e
    | ⟨.ok _, scanned⟩ => return .ok (.ofScan
        (by rw [← checkSourceWork_result]; exact listed ▸ decoded)
        (by rw [← tokensLoop_result exact' (spent := 0), ← lengthWork_result]; exact counted ▸ scanned))

@[simp] theorem lexLosslessWork_result {spell : StringSpelling} (exact' : spell.Exact) (src : ByteArray)
    (bytes : List UInt8) (listed : src.data.toList = bytes) (fileId : ConcreteSpec.Core.FileId) :
    (lexLosslessWork spell exact' src bytes listed fileId).result = lexLossless src fileId := by
  subst listed
  simp only [lexLosslessWork, work_bind_result, WorkM.attach]
  unfold lexLossless
  split
  · rename_i e found _
    have decoded : checkSource src.data.toList = .error e := by
      rw [← checkSourceWork_result]; exact found
    split
    · rename_i e' decoded'
      cases decoded.symm.trans decoded'
      exact congrArg Except.error (encodingFailureWork_result ..)
    · rename_i decoded'
      cases decoded.symm.trans decoded'
  · rename_i cs found _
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
          rw [← tokensLoop_result exact' (spent := 0), ← lengthWork_result]; exact found
        split
        · rename_i scanned'
          cases scanned.symm.trans scanned'
          rfl
        · rename_i scanned'
          cases scanned.symm.trans scanned'
      · rename_i pieces found _
        have scanned : tokens fileId cs.length cs {} false [] = .ok pieces := by
          rw [← tokensLoop_result exact' (spent := 0), ← lengthWork_result]; exact found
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
its decoded text as bytes, then as an array of cells, then as a list. -/
def pieceBytes : Piece → Nat
  | .token (.stringLiteral text) span => (span.stop - span.start) + 3 * text.utf8ByteSize
  | piece => piece.span.stop - piece.span.start

/-- Retain the pieces, last first, each with the copies `pieceBytes` counts, and put each in its run. -/
private def retainLoop (stream : LosslessStream) :
    List {piece // piece ∈ stream.pieces} → Runs → Nat → WorkM Runs
  | [], runs, spent => do
    WorkM.charge spent
    return runs
  | piece :: rest, runs, spent =>
    retainLoop stream rest (runs.prepend (retainPiece stream piece)) (spent + 1 + pieceBytes piece.val)

/-- The tokens and the trivia before each, into two arrays whose capacity is reserved. -/
private def entriesLoop : List (List RawPiece × RetainedToken) → Array RetainedToken → Array (Array RawPiece) →
    Nat → WorkM (Array RetainedToken × Array (Array RawPiece))
  | [], tokens, trivia, spent => do
    WorkM.charge spent
    return (tokens, trivia)
  | entry :: rest, tokens, trivia, spent =>
    WorkM.thread (spent + 1) (toArrayWork entry.1) fun before spent =>
      entriesLoop rest (tokens.push entry.2) (trivia.push before) spent

def Runs.streamWork (runs : Runs) (source : Source) : WorkM ConcreteSpec.StageInterface.TokenStream := do
  let count ← lengthWork runs.entries
  let (tokens, trivia) ← entriesLoop runs.entries (Array.emptyWithCapacity count)
    (Array.emptyWithCapacity (count + 1)) 0
  let last ← toArrayWork runs.trailing
  return ⟨source, tokens, trivia.push last⟩

/-- `retain` with its charge. Pairing the pieces with their membership is a cast. -/
def retainWork (source : Source) (stream : LosslessStream) :
    WorkM ConcreteSpec.StageInterface.TokenStream := do
  let pieces ← WorkM.reverse stream.pieces.attach
  let runs ← retainLoop stream pieces ⟨[], []⟩ 0
  runs.streamWork source

private theorem retainLoop_eq (stream : LosslessStream) (pieces : List {piece // piece ∈ stream.pieces})
    (runs : Runs) (spent : Nat) :
    (retainLoop stream pieces runs spent).result =
        pieces.foldl (fun runs piece => runs.prepend (retainPiece stream piece)) runs ∧
      (retainLoop stream pieces runs spent).cost =
        spent + pieces.length + (pieces.map fun piece => pieceBytes piece.val).sum := by
  induction pieces generalizing runs spent with
  | nil => exact ⟨rfl, rfl⟩
  | cons piece rest ih =>
    obtain ⟨same, cost⟩ := ih (runs.prepend (retainPiece stream piece)) (spent + 1 + pieceBytes piece.val)
    refine ⟨same, ?_⟩
    simp only [retainLoop, cost, List.length_cons, List.map_cons, List.sum_cons]
    omega

private theorem entriesLoop_eq (entries : List (List RawPiece × RetainedToken)) (tokens : Array RetainedToken)
    (trivia : Array (Array RawPiece)) (spent : Nat) :
    (entriesLoop entries tokens trivia spent).result =
        (tokens ++ (entries.map Prod.snd).toArray, trivia ++ (entries.map (List.toArray ∘ Prod.fst)).toArray) ∧
      (entriesLoop entries tokens trivia spent).cost =
        spent + entries.length + 2 * (entries.map fun entry => entry.1.length).sum := by
  induction entries generalizing tokens trivia spent with
  | nil => simp [entriesLoop, work_bind_result, work_bind_cost, work_pure_result, work_pure_cost]
  | cons entry rest ih =>
    obtain ⟨same, cost⟩ := ih (tokens.push entry.2) (trivia.push entry.1.toArray) (spent + 1 + 2 * entry.1.length)
    refine ⟨by simp [entriesLoop, WorkM.thread_eq, same], ?_⟩
    simp only [entriesLoop, WorkM.thread_eq, toArrayWork_result, toArrayWork_cost, cost, List.length_cons,
      List.map_cons, List.sum_cons]
    omega

@[simp] theorem Runs.streamWork_result (runs : Runs) (source : Source) :
    (runs.streamWork source).result = runs.stream source := by
  simp [Runs.streamWork, Runs.stream, work_bind_result, work_pure_result, (entriesLoop_eq ..).1]

theorem Runs.streamWork_cost (runs : Runs) (source : Source) :
    (runs.streamWork source).cost = 2 * runs.entries.length +
      2 * (runs.entries.map fun entry => entry.1.length).sum + 2 * runs.trailing.length := by
  simp only [Runs.streamWork, work_bind_cost, work_pure_cost, lengthWork_cost, (entriesLoop_eq ..).2,
    toArrayWork_cost]
  omega

private theorem retained_runs (stream : LosslessStream) :
    stream.pieces.attach.reverse.foldl (fun runs piece => runs.prepend (retainPiece stream piece)) ⟨[], []⟩ =
      group (stream.pieces.attach.map (retainPiece stream)) := by
  rw [List.foldl_reverse, group, List.foldr_map]

@[simp] theorem retainWork_result (source : Source) (stream : LosslessStream) :
    (retainWork source stream).result = retain source stream := by
  simp only [retainWork, retain, work_bind_result, WorkM.reverse_result, (retainLoop_eq ..).1, retained_runs,
    Runs.streamWork_result]

theorem retainWork_cost_eq (source : Source) (stream : LosslessStream) :
    (retainWork source stream).cost =
      2 * stream.pieces.length + (stream.pieces.map pieceBytes).sum +
        ((group (stream.pieces.attach.map (retainPiece stream))).streamWork source).cost := by
  have copies : (stream.pieces.attach.reverse.map fun piece => pieceBytes piece.val).sum =
      (stream.pieces.map pieceBytes).sum := by
    rw [List.map_reverse, List.sum_reverse]
    conv => rhs; rw [← List.attach_map_subtype_val stream.pieces, List.map_map]
    rfl
  simp only [retainWork, work_bind_cost, WorkM.reverse_cost, WorkM.reverse_result, (retainLoop_eq ..).1,
    (retainLoop_eq ..).2, retained_runs, copies, List.length_reverse, List.length_attach]
  omega

end Bridge

/-- The lexer on the bytes of the project's file, once they are an array and a list. -/
def lexFileWork (spell : StringSpelling) (exact' : spell.Exact)
    (source : ConcreteSpec.StageInterface.Source) (src : ByteArray) (bytes : List UInt8)
    (listed : src.data.toList = bytes) :
    WorkM (Except Concrete.Interfaces.LexRefusal ConcreteSpec.StageInterface.TokenStream) := do
  match ← (lexLosslessWork spell exact' src bytes listed source.entryFile).attach with
  | ⟨.ok stream, _⟩ => return .ok (← Bridge.retainWork source stream)
  | ⟨.error _, refused⟩ => return .error (stageRefusal ((lexLosslessWork_result ..).symm.trans refused))

/-- The registered lexer with its charge, from the project's file to the retained stream. The spelling
rule is a parameter so that the control can run the arm ISS-0200 removed. -/
def lexStreamWith (spell : StringSpelling) (exact' : spell.Exact)
    (source : ConcreteSpec.StageInterface.Source) :
    WorkM (Except Concrete.Interfaces.LexRefusal ConcreteSpec.StageInterface.TokenStream) := do
  WorkM.charge 1
  match source.project.fileAt source.entryFile with
  | none => return .error (.missingFile source.entryFile)
  | some file =>
    let bytes ← mapWork UInt8.ofNat file.source.bytes
    let ⟨src, built⟩ ← (byteArrayWork bytes).attach
    lexFileWork spell exact' source src bytes (by rw [← built, byteArrayWork_result])

/-- Forgetting the charge gives exactly the production lexer's result, accepted stream or refusal. -/
@[simp] theorem lexStreamWith_result {spell : StringSpelling} (exact' : spell.Exact)
    (source : ConcreteSpec.StageInterface.Source) :
    (lexStreamWith spell exact' source).result = lexStream source := by
  have onFile (src : ByteArray) (bytes : List UInt8) (listed : src.data.toList = bytes) :
      (lexFileWork spell exact' source src bytes listed).result =
        match h : lexLossless src source.entryFile with
        | .ok stream => .ok (Bridge.retain source stream)
        | .error _ => .error (stageRefusal h) := by
    simp only [lexFileWork, work_bind_result, WorkM.attach]
    split
    · rename_i stream found _
      have scanned : lexLossless src source.entryFile = .ok stream := by
        rw [← lexLosslessWork_result exact' src bytes listed]; exact found
      split
      · rename_i scanned'
        cases scanned.symm.trans scanned'
        exact congrArg Except.ok (Bridge.retainWork_result ..)
      · rename_i scanned'
        cases scanned.symm.trans scanned'
    · rename_i e found _
      have scanned : lexLossless src source.entryFile = .error e := by
        rw [← lexLosslessWork_result exact' src bytes listed]; exact found
      split
      · rename_i scanned'
        cases scanned.symm.trans scanned'
      · rename_i scanned'
        cases scanned.symm.trans scanned'
        rfl
  simp only [lexStreamWith, work_bind_result]
  unfold lexStream
  cases source.project.fileAt source.entryFile with
  | none => rfl
  | some file =>
    simp only [work_bind_result, WorkM.attach, onFile, byteArrayWork_result, mapWork_result]
    rfl

/-- The charged production lexer. -/
def lexStreamWork : ConcreteSpec.StageInterface.Source →
    WorkM (Except Concrete.Interfaces.LexRefusal ConcreteSpec.StageInterface.TokenStream) :=
  lexStreamWith consumedSpell consumedSpell_exact

@[simp] theorem lexStreamWork_result (source : ConcreteSpec.StageInterface.Source) :
    (lexStreamWork source).result = lexStream source := lexStreamWith_result ..

/-- The charged `lexLossless`, from the bytes as the runtime holds them. `ByteArray.data` copies every byte
to an array, paid here, and `toListWork` pays for moving every cell to a list. -/
def lexLosslessEntryWork (src : ByteArray) (fileId : ConcreteSpec.Core.FileId) :
    WorkM (Except Refusal LosslessStream) := do
  WorkM.charge src.size
  let ⟨bytes, listed⟩ ← (toListWork src.data).attach
  lexLosslessWork consumedSpell consumedSpell_exact src bytes listed fileId

@[simp] theorem lexLosslessEntryWork_result (src : ByteArray) (fileId : ConcreteSpec.Core.FileId) :
    (lexLosslessEntryWork src fileId).result = lexLossless src fileId :=
  lexLosslessWork_result consumedSpell_exact src _ rfl fileId

end Concrete.Lex

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- this module realizes the equation lemmas of its definitions, once, so every importer shares one realization.
#guard_msgs (drop info) in #print axioms Concrete.Lex.Bridge.pieceBytes._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms Concrete.Lex.Bridge.pieceBytes._sparseCasesOn_2.else_eq
#guard_msgs (drop info) in #print axioms Concrete.Lex.Bridge.pieceBytes.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Lex.consumedSpell.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Lex.lexLosslessEntryWork.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Lex.lexStreamWork.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Lex.toListWork.eq_1
