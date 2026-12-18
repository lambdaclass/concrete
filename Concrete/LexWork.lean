import Concrete.Lex
import Concrete.WorkLoop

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
* in every function reached from a root, before the compiler optimizes it, a charge carrier (a value whose
  type mentions a charge anywhere: after arrows, inside a type of the project, under a type application)
  flows only where the audit allows it: returned or passed to a join point; given to a listed operation at
  an argument it runs (`bind`'s action and next function, `WorkM.attach`, a cast, `WorkLoop.run`'s step);
  given, in an application that supplies every parameter, to a project function at a parameter whose
  declared type is a carrier, that function audited in turn; captured by a closure (a captured charge run by
  the closure on every path, the closure itself run); or a bundle (`BoundedWork.mk`'s `work` in any
  function, `BoundedWork.run` only in a root). A charge must be run on every path. Everything else is refused: a carrier given to a
  local function, in a partial application, to a generic or other non-carrier parameter, to a toolchain
  function, to an operation that is not listed, to a function value or a constructor, held as data,
  projected or taken apart, or given to code without a definition; a read of a charge's result or cost; and
  a variable whose type the audit does not know. The full list is in `Concrete.Driver.RefusalWork` ("What is
  audited and what is read");
* every `WorkLoop.run` reached is given a reviewed step, by name or in a closure that applies it to all its
  arguments (`tokensLoop`), every other recursive function reached is a reviewed loop, and every toolchain
  function called is constant-time or called from a reviewed site.

The audit checks the shape of the compiled code; it does not prove that a charge matches the work it stands
for. It does not catch a step that charges less than the work it does, nor a charge given at a parameter whose
type is a carrier only through a type computed from another argument (ISS-0205;
`Concrete.Driver.RefusalWork`, "What is not caught").

**One unit** is one list or array cell visited or built in one pass, one byte moved by a primitive
of the runtime, or one test of a function that neither loops nor recurses. A function of the last
kind carries a numeral: the number of cells it can look at (`decodeStepWork`, `decodeSuffixWork`,
`byteLiteralWork`). A scanner that reads a cell twice pays twice: `rescanSpell` is the string arm
before ISS-0200 and pays for both walks to the end of the file. No linear bound holds for it
(`rescan_unbounded`), so it cannot be the lexer's bounded root (`rescan_not_bounded`).

**Every pass is a loop of `WorkLoop.run`**, except the charged reversal `WorkM.reverse`, a reviewed loop
whose cost is proved (`WorkM.reverse_cost`); the trial of a spelling (`prefixRestWork`) included: a step
from a state, which does its work in `WorkM` and gives the result or the next state. `run` holds the running
total, adds the charge each step returns to it and makes the next call itself, so no code here receives a
total. Where a step may pass a charge it computes is limited to the audit's flows above. The specialized loop
is the compiled form, and the native stack stays constant. What the passes pay for:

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

Every pass is a step of `WorkLoop.run`, so the definition is also the code that runs: constant native stack,
and no second version of it. A pass that builds a list builds it reversed and pays again to reverse it. -/

section ListPasses
variable {α β : Type}

/-- The cells counted are the units charged. -/
@[inline] private def lengthStep : (s : List α × Nat) → WorkM (WorkLoop.Next (·.1.length) s Nat)
  | ([], count) => pure (.inl count)
  | (_ :: rest, count) => do
    WorkM.charge 1
    return .inr ⟨(rest, count + 1), Nat.lt_succ_self _⟩

private def lengthLoop (cells : List α) (count : Nat) : WorkM Nat := WorkLoop.run _ lengthStep (cells, count)

def lengthWork (cells : List α) : WorkM Nat := lengthLoop cells 0

@[inline] private def mapStep (f : α → β) :
    (s : List α × List β) → WorkM (WorkLoop.Next (·.1.length) s (List β))
  | ([], acc) => do
    let mapped ← WorkM.reverse acc
    return .inl mapped
  | (a :: rest, acc) => do
    WorkM.charge 1
    return .inr ⟨(rest, f a :: acc), Nat.lt_succ_self _⟩

@[inline] private def mapLoop (f : α → β) (cells : List α) (acc : List β) : WorkM (List β) :=
  WorkLoop.run _ (mapStep f) (cells, acc)

@[inline] def mapWork (f : α → β) (cells : List α) : WorkM (List β) := mapLoop f cells []

@[inline] private def foldlStep (f : β → α → β) : (s : β × List α) → WorkM (WorkLoop.Next (·.2.length) s β)
  | (acc, []) => pure (.inl acc)
  | (acc, a :: rest) => do
    WorkM.charge 1
    return .inr ⟨(f acc a, rest), Nat.lt_succ_self _⟩

@[inline] private def foldlLoop (f : β → α → β) (acc : β) (cells : List α) : WorkM β :=
  WorkLoop.run _ (foldlStep f) (acc, cells)

@[inline] def foldlWork (f : β → α → β) (acc : β) (cells : List α) : WorkM β := foldlLoop f acc cells

@[inline] private def foldTakeStep (f : β → α → β) :
    (s : Nat × β × List α) → WorkM (WorkLoop.Next (·.2.2.length) s (β × List α))
  | (n + 1, acc, a :: rest) => do
    WorkM.charge 1
    return .inr ⟨(n, f acc a, rest), Nat.lt_succ_self _⟩
  | (_, acc, rest) => pure (.inl (acc, rest))

/-- Fold over the first `n` cells and return the cells after them: one walk for `take` and `drop`. -/
@[inline] def foldTakeWork (f : β → α → β) (n : Nat) (acc : β) (cells : List α) : WorkM (β × List α) :=
  WorkLoop.run _ (foldTakeStep f) (n, acc, cells)

@[inline] private def pushStep : (s : List α × Array α) → WorkM (WorkLoop.Next (·.1.length) s (Array α))
  | ([], acc) => pure (.inl acc)
  | (a :: rest, acc) => do
    WorkM.charge 1
    return .inr ⟨(rest, acc.push a), Nat.lt_succ_self _⟩

private def pushLoop (cells : List α) (acc : Array α) : WorkM (Array α) := WorkLoop.run _ pushStep (cells, acc)

/-- Measure the list to reserve the array's capacity, then push every cell: no push moves the array. -/
def toArrayWork (cells : List α) : WorkM (Array α) := do
  let count ← lengthWork cells
  pushLoop cells (Array.emptyWithCapacity count)

/-- The primitive that turns an array into a list moves every cell once. -/
def toListWork (cells : Array α) : WorkM (List α) := do
  WorkM.charge cells.size
  return cells.toList

private theorem lengthLoop_eq (cells : List α) (count : Nat) :
    (lengthLoop cells count).result = count + cells.length ∧ (lengthLoop cells count).cost = cells.length := by
  induction cells generalizing count with
  | nil => exact WorkLoop.run_stop rfl
  | cons a rest ih =>
    obtain ⟨same, cost⟩ := WorkLoop.run_next (step := lengthStep) (s := (a :: rest, count)) rfl
    obtain ⟨same', cost'⟩ := ih (count + 1)
    unfold lengthLoop at *
    rw [same, cost, same', cost']
    simp only [lengthStep, work_bind_cost, WorkM.charge_cost, work_pure_cost, List.length_cons]
    omega

@[simp] theorem lengthWork_result (cells : List α) : (lengthWork cells).result = cells.length := by
  simp [lengthWork, (lengthLoop_eq cells 0).1]

@[simp] theorem lengthWork_cost (cells : List α) : (lengthWork cells).cost = cells.length :=
  (lengthLoop_eq cells 0).2

private theorem mapLoop_eq (f : α → β) (cells : List α) (acc : List β) :
    (mapLoop f cells acc).result = acc.reverse ++ cells.map f ∧
      (mapLoop f cells acc).cost = acc.length + 2 * cells.length := by
  induction cells generalizing acc with
  | nil =>
    obtain ⟨same, cost⟩ := WorkLoop.run_stop (step := mapStep f) (s := ([], acc)) rfl
    unfold mapLoop
    rw [same, cost]
    simp [mapStep, work_bind_cost, work_pure_cost]
  | cons a rest ih =>
    obtain ⟨same, cost⟩ := WorkLoop.run_next (step := mapStep f) (s := (a :: rest, acc)) rfl
    obtain ⟨same', cost'⟩ := ih (f a :: acc)
    unfold mapLoop at *
    rw [same, cost, same', cost']
    simp only [mapStep, work_bind_cost, WorkM.charge_cost, work_pure_cost, List.length_cons]
    exact ⟨by simp, by omega⟩

@[simp] theorem mapWork_result (f : α → β) (cells : List α) :
    (mapWork f cells).result = cells.map f := by
  simp [mapWork, (mapLoop_eq f cells []).1]

@[simp] theorem mapWork_cost (f : α → β) (cells : List α) : (mapWork f cells).cost = 2 * cells.length := by
  simp [mapWork, (mapLoop_eq f cells []).2]

private theorem foldlLoop_eq (f : β → α → β) (acc : β) (cells : List α) :
    (foldlLoop f acc cells).result = cells.foldl f acc ∧ (foldlLoop f acc cells).cost = cells.length := by
  induction cells generalizing acc with
  | nil => exact WorkLoop.run_stop rfl
  | cons a rest ih =>
    obtain ⟨same, cost⟩ := WorkLoop.run_next (step := foldlStep f) (s := (acc, a :: rest)) rfl
    obtain ⟨same', cost'⟩ := ih (f acc a)
    unfold foldlLoop at *
    rw [same, cost, same', cost']
    simp only [foldlStep, work_bind_cost, WorkM.charge_cost, work_pure_cost, List.length_cons, List.foldl_cons]
    exact ⟨trivial, by omega⟩

@[simp] theorem foldlWork_result (f : β → α → β) (acc : β) (cells : List α) :
    (foldlWork f acc cells).result = cells.foldl f acc := (foldlLoop_eq f acc cells).1

@[simp] theorem foldlWork_cost (f : β → α → β) (acc : β) (cells : List α) :
    (foldlWork f acc cells).cost = cells.length := (foldlLoop_eq f acc cells).2

private theorem foldTakeWork_eq (f : β → α → β) (n : Nat) (acc : β) (cells : List α) :
    (foldTakeWork f n acc cells).result = ((cells.take n).foldl f acc, cells.drop n) ∧
      (foldTakeWork f n acc cells).cost = min n cells.length := by
  induction cells generalizing n acc with
  | nil => cases n <;> exact WorkLoop.run_stop rfl
  | cons a rest ih =>
    cases n with
    | zero => exact WorkLoop.run_stop rfl
    | succ n =>
      obtain ⟨same, cost⟩ := WorkLoop.run_next (step := foldTakeStep f) (s := (n + 1, acc, a :: rest)) rfl
      obtain ⟨same', cost'⟩ := ih n (f acc a)
      unfold foldTakeWork at *
      rw [same, cost, same', cost']
      simp only [foldTakeStep, work_bind_cost, WorkM.charge_cost, work_pure_cost, List.length_cons,
        List.take_succ_cons, List.foldl_cons, List.drop_succ_cons]
      exact ⟨trivial, by omega⟩

@[simp] theorem foldTakeWork_result (f : β → α → β) (n : Nat) (acc : β) (cells : List α) :
    (foldTakeWork f n acc cells).result = ((cells.take n).foldl f acc, cells.drop n) :=
  (foldTakeWork_eq f n acc cells).1

@[simp] theorem foldTakeWork_cost (f : β → α → β) (n : Nat) (acc : β) (cells : List α) :
    (foldTakeWork f n acc cells).cost = min n cells.length := (foldTakeWork_eq f n acc cells).2

private theorem pushLoop_eq (cells : List α) (acc : Array α) :
    (pushLoop cells acc).result = acc ++ cells.toArray ∧ (pushLoop cells acc).cost = cells.length := by
  induction cells generalizing acc with
  | nil =>
    obtain ⟨same, cost⟩ := WorkLoop.run_stop (step := pushStep) (s := ([], acc)) rfl
    unfold pushLoop
    rw [same, cost]
    simp [pushStep, work_pure_cost]
  | cons a rest ih =>
    obtain ⟨same, cost⟩ := WorkLoop.run_next (step := pushStep) (s := (a :: rest, acc)) rfl
    obtain ⟨same', cost'⟩ := ih (acc.push a)
    unfold pushLoop at *
    rw [same, cost, same', cost']
    simp only [pushStep, work_bind_cost, WorkM.charge_cost, work_pure_cost, List.length_cons]
    exact ⟨by simp, by omega⟩

@[simp] theorem toArrayWork_result (cells : List α) : (toArrayWork cells).result = cells.toArray := by
  simp [toArrayWork, work_bind_result, (pushLoop_eq cells _).1]

@[simp] theorem toArrayWork_cost (cells : List α) : (toArrayWork cells).cost = 2 * cells.length := by
  simp only [toArrayWork, work_bind_cost, lengthWork_cost, (pushLoop_eq cells _).2]
  omega

@[simp] theorem toListWork_result (cells : Array α) : (toListWork cells).result = cells.toList := rfl

@[simp] theorem toListWork_cost (cells : Array α) : (toListWork cells).cost = cells.size := rfl

end ListPasses

@[inline] private def bytesStep : (s : List UInt8 × ByteArray) → WorkM (WorkLoop.Next (·.1.length) s ByteArray)
  | ([], acc) => pure (.inl acc)
  | (byte :: rest, acc) => do
    WorkM.charge 1
    return .inr ⟨(rest, acc.push byte), Nat.lt_succ_self _⟩

private def bytesLoop (bytes : List UInt8) (acc : ByteArray) : WorkM ByteArray :=
  WorkLoop.run _ bytesStep (bytes, acc)

/-- The byte array of a list: measured, then each byte written once. -/
def byteArrayWork (bytes : List UInt8) : WorkM ByteArray := do
  let count ← lengthWork bytes
  bytesLoop bytes (ByteArray.emptyWithCapacity count)

private theorem bytesLoop_eq (bytes : List UInt8) (acc : ByteArray) :
    (bytesLoop bytes acc).result = ⟨acc.data ++ bytes.toArray⟩ ∧ (bytesLoop bytes acc).cost = bytes.length := by
  induction bytes generalizing acc with
  | nil =>
    obtain ⟨same, cost⟩ := WorkLoop.run_stop (step := bytesStep) (s := ([], acc)) rfl
    unfold bytesLoop
    rw [same, cost]
    simp [bytesStep, work_pure_cost]
  | cons byte rest ih =>
    obtain ⟨same, cost⟩ := WorkLoop.run_next (step := bytesStep) (s := (byte :: rest, acc)) rfl
    obtain ⟨same', cost'⟩ := ih (acc.push byte)
    unfold bytesLoop at *
    rw [same, cost, same', cost']
    simp only [bytesStep, work_bind_cost, WorkM.charge_cost, work_pure_cost, List.length_cons]
    exact ⟨congrArg ByteArray.mk (by simp [ByteArray.push]), by omega⟩

@[simp] theorem byteArrayWork_result (bytes : List UInt8) : (byteArrayWork bytes).result = ⟨bytes.toArray⟩ := by
  simp only [byteArrayWork, work_bind_result, (bytesLoop_eq bytes _).1]
  exact congrArg ByteArray.mk (Array.empty_append ..)

@[simp] theorem byteArrayWork_cost (bytes : List UInt8) : (byteArrayWork bytes).cost = 2 * bytes.length := by
  simp only [byteArrayWork, work_bind_cost, lengthWork_cost, (bytesLoop_eq bytes _).2]
  omega

/-! ## Decoding -/

/-- `decodeStep` looks at no more than four bytes and builds a chunk of no more than four, which the loop
then measures. -/
@[inline] def decodeStepWork (off : Nat) (input : List UInt8) : WorkM (Except DecodeError (ScalarStep input)) := do
  WorkM.charge 12
  return decodeStep off input

/-- One chunk: the decoder's test of at most four bytes, then the chunk's scalar kept. -/
@[inline] private def decodeChunkStep (source : Bool) :
    (s : Nat × Nat × List UInt8 × List Nat) → WorkM (WorkLoop.Next (·.1) s (Except DecodeError (List Nat)))
  | (_, _, [], acc) => do
    let decoded ← WorkM.reverse acc
    return .inl (.ok decoded)
  | (0, off, _ :: _, _) => pure (.inl (.error ⟨off, .truncated⟩))
  | (fuel + 1, off, a :: bs, acc) => do
    match ← decodeStepWork off (a :: bs) with
    | .error e => return .inl (.error e)
    | .ok s =>
      if source && s.value == 0 then return .inl (.error ⟨off, .nul⟩)
      else if source && s.value == 0xFEFF then return .inl (.error ⟨off, .bom⟩)
      else return .inr ⟨(fuel, off + s.chunk.length, s.rest, s.value :: acc), Nat.lt_succ_self _⟩

private def decodeLoopWork (source : Bool) (fuel off : Nat) (input : List UInt8) (acc : List Nat) :
    WorkM (Except DecodeError (List Nat)) :=
  WorkLoop.run _ (decodeChunkStep source) (fuel, off, input, acc)

def checkSourceWork (bytes : List UInt8) : WorkM (Except DecodeError (List Nat)) := do
  let fuel ← lengthWork bytes
  decodeLoopWork true fuel 0 bytes []

private theorem decodeLoopWork_eq (source : Bool) (fuel off : Nat) (input : List UInt8) (acc : List Nat) :
    (decodeLoopWork source fuel off input acc).result = decodeFuel source fuel off input acc ∧
      (decodeLoopWork source fuel off input acc).cost ≤ 13 * input.length + acc.length := by
  induction fuel generalizing off input acc with
  | zero =>
    obtain ⟨same, cost⟩ := WorkLoop.run_step _ (decodeChunkStep source) (0, off, input, acc)
    unfold decodeLoopWork
    rw [same, cost]
    cases input <;>
      simp [decodeChunkStep, decodeFuel, work_bind_result, work_bind_cost, work_pure_result, work_pure_cost]
  | succ fuel ih =>
    obtain ⟨same, cost⟩ := WorkLoop.run_step _ (decodeChunkStep source) (fuel + 1, off, input, acc)
    unfold decodeLoopWork at *
    rw [same, cost]
    cases input with
    | nil =>
      simp [decodeChunkStep, decodeFuel, work_bind_result, work_bind_cost, work_pure_result, work_pure_cost]
    | cons a bs =>
      have many : (a :: bs).length = bs.length + 1 := rfl
      simp only [decodeChunkStep, decodeFuel, decodeStepWork, work_bind_result, work_bind_cost,
        work_pure_result, WorkM.charge_cost]
      cases decodeStep off (a :: bs) with
      | error => simp only [work_pure_result, work_pure_cost]; exact ⟨by simp, by omega⟩
      | ok s =>
        dsimp only
        by_cases nul : (source && s.value == 0) = true
        · simp only [nul, ↓reduceIte, work_pure_result, work_pure_cost]; exact ⟨by simp, by omega⟩
        · by_cases bom : (source && s.value == 0xFEFF) = true
          · simp only [nul, bom, Bool.false_eq_true, ↓reduceIte, work_pure_result, work_pure_cost]
            exact ⟨by simp, by omega⟩
          · obtain ⟨same, cost⟩ := ih (off + s.chunk.length) s.rest (s.value :: acc)
            have split := congrArg List.length s.split
            have some' : 0 < s.chunk.length := List.length_pos_iff.mpr (encodes_nonempty s.encodes)
            simp only [List.length_append, List.length_cons] at split cost
            simp only [nul, bom, Bool.false_eq_true, ↓reduceIte, work_pure_result, work_pure_cost]
            exact ⟨same, by omega⟩

@[simp] theorem checkSourceWork_result (bytes : List UInt8) :
    (checkSourceWork bytes).result = checkSource bytes := by
  simp only [checkSourceWork, work_bind_result, (decodeLoopWork_eq ..).1, lengthWork_result]
  rfl

theorem checkSourceWork_cost (bytes : List UInt8) : (checkSourceWork bytes).cost ≤ 14 * bytes.length := by
  have scan := (decodeLoopWork_eq true bytes.length 0 bytes []).2
  simp only [checkSourceWork, work_bind_cost, lengthWork_cost, lengthWork_result, List.length_nil] at *
  omega

/-! ## Token classes -/

@[inline] private def scanIdentStep :
    (s : List Nat × List Nat) → WorkM (WorkLoop.Next (·.1.length) s (List Nat × List Nat))
  | ([], acc) => do
    let body ← WorkM.reverse acc
    return .inl (body, [])
  | (c :: cs, acc) => do
    WorkM.charge 1
    if IdentContinue c then return .inr ⟨(cs, c :: acc), Nat.lt_succ_self _⟩
    else
      let body ← WorkM.reverse acc
      return .inl (body, c :: cs)

private def scanIdentLoop (cs acc : List Nat) : WorkM (List Nat × List Nat) := WorkLoop.run _ scanIdentStep (cs, acc)

def scanIdentBodyWork (cs : List Nat) : WorkM (List Nat × List Nat) := scanIdentLoop cs []

private theorem scanIdentLoop_eq (cs acc : List Nat) :
    (scanIdentLoop cs acc).result = (acc.reverse ++ (scanIdentBody cs).1, (scanIdentBody cs).2) ∧
      (scanIdentLoop cs acc).cost ≤ acc.length + 2 * (scanIdentBody cs).1.length + 1 := by
  induction cs generalizing acc with
  | nil =>
    obtain ⟨same, cost⟩ := WorkLoop.run_step _ scanIdentStep ([], acc)
    unfold scanIdentLoop
    rw [same, cost]
    simp [scanIdentStep, scanIdentBody, work_bind_result, work_bind_cost, work_pure_result, work_pure_cost]
  | cons c cs ih =>
    unfold scanIdentLoop at *
    rw [WorkLoop.run_eq]
    simp only [scanIdentStep, scanIdentBody, work_bind_result, work_bind_cost, WorkM.charge_cost]
    by_cases more : IdentContinue c
    · obtain ⟨same, cost⟩ := ih (c :: acc)
      simp only [more, ↓reduceIte, work_pure_result, work_pure_cost, Sum.elim_inr]
      refine ⟨by simp [same], ?_⟩
      simp only [List.length_cons] at *
      omega
    · simp only [more, ↓reduceIte, work_bind_result, work_bind_cost, work_pure_result, work_pure_cost,
        Sum.elim_inl, WorkM.reverse_result, WorkM.reverse_cost, List.append_nil, List.length_nil]
      exact ⟨by simp, by omega⟩

@[simp] theorem scanIdentBodyWork_result (cs : List Nat) :
    (scanIdentBodyWork cs).result = scanIdentBody cs := by
  simp [scanIdentBodyWork, (scanIdentLoop_eq cs []).1]

theorem scanIdentBodyWork_cost (cs : List Nat) :
    (scanIdentBodyWork cs).cost ≤ 2 * (scanIdentBody cs).1.length + 1 := by
  have cost := (scanIdentLoop_eq cs []).2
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
@[inline] private def textStep : (s : List Nat × String) → WorkM (WorkLoop.Next (·.1.length) s String)
  | ([], acc) => pure (.inl acc)
  | (c :: cs, acc) => do
    let char := Char.ofNat c
    WorkM.charge (1 + 3 * char.utf8Size)
    return .inr ⟨(cs, acc.push char), Nat.lt_succ_self _⟩

private def textLoop (cs : List Nat) (acc : String) : WorkM String := WorkLoop.run _ textStep (cs, acc)

def scalarTextWork (cs : List Nat) : WorkM String := textLoop cs ""

private theorem textLoop_eq (cs : List Nat) (acc : String) :
    (textLoop cs acc).result = acc ++ scalarText cs ∧ (textLoop cs acc).cost ≤ 13 * cs.length := by
  induction cs generalizing acc with
  | nil =>
    obtain ⟨same, cost⟩ := WorkLoop.run_step _ textStep ([], acc)
    unfold textLoop
    rw [same, cost]
    simp [textStep, scalarText, work_pure_result, work_pure_cost]
  | cons c cs ih =>
    obtain ⟨same, cost⟩ := WorkLoop.run_step _ textStep (c :: cs, acc)
    obtain ⟨same', cost'⟩ := ih (acc.push (Char.ofNat c))
    unfold textLoop at *
    rw [same, cost]
    have small := (Char.ofNat c).utf8Size_le_four
    simp only [textStep, work_bind_result, work_bind_cost, work_pure_result, work_pure_cost, WorkM.charge_cost]
    refine ⟨same'.trans ?_, by simp only [List.length_cons]; omega⟩
    simp only [scalarText, List.map_cons, String.ofList_cons, String.push_eq_append, String.append_assoc]

@[simp] theorem scalarTextWork_result (cs : List Nat) : (scalarTextWork cs).result = scalarText cs := by
  simp [scalarTextWork, (textLoop_eq cs "").1]

theorem scalarTextWork_cost (cs : List Nat) : (scalarTextWork cs).cost ≤ 13 * cs.length := by
  have cost := (textLoop_eq cs "").2
  simpa [scalarTextWork] using cost

/-- No spelling of the token catalogs is longer, in bytes. -/
def catalogWidth : Nat := 8

/-- The answer of a search that found `entry`. Kept out of the loop, so the loop only reads the catalog: built
in the loop, its answer would reuse the catalog's cells, and the catalog would be copied for each search. -/
@[noinline] private def lookupFound {α : Type} (entry : String × α) : Option (String × α) := some entry

/-- One entry: its bytes compared with the name, at most `catalogWidth`, and the entry itself. -/
@[inline] private def lookupStep {α : Type} (name : String) :
    (s : List (String × α)) → WorkM (WorkLoop.Next (·.length) s (Option (String × α)))
  | [] => pure (.inl none)
  | entry :: rest => do
    WorkM.charge (catalogWidth + 1)
    if entry.1 == name then return .inl (lookupFound entry)
    else return .inr ⟨rest, Nat.lt_succ_self _⟩

private def lookupLoop {α : Type} (name : String) (table : List (String × α)) : WorkM (Option (String × α)) :=
  WorkLoop.run _ (lookupStep name) table

/-- Look a spelling up in a catalog, paying for each entry visited and its bytes compared. -/
@[inline] def lookupWork {α : Type} (name : String) (table : List (String × α)) : WorkM (Option (String × α)) :=
  lookupLoop name table

private theorem lookupLoop_eq {α : Type} (name : String) (table : List (String × α)) :
    (lookupLoop name table).result = table.find? (fun entry => entry.1 == name) ∧
      (lookupLoop name table).cost ≤ 9 * table.length := by
  induction table with
  | nil => exact ⟨(WorkLoop.run_stop rfl).1, Nat.le_of_eq (WorkLoop.run_stop rfl).2⟩
  | cons entry rest ih =>
    obtain ⟨same, cost⟩ := WorkLoop.run_step _ (lookupStep name) (entry :: rest)
    unfold lookupLoop at *
    rw [same, cost]
    have width : catalogWidth = 8 := rfl
    simp only [lookupStep, List.find?_cons, List.length_cons, work_bind_result, work_bind_cost, WorkM.charge_cost]
    cases entry.1 == name with
    | true => exact ⟨rfl, by simp only [↓reduceIte, work_pure_cost, work_pure_result]; omega⟩
    | false => exact ⟨ih.1, by simp only [Bool.false_eq_true, ↓reduceIte, work_pure_cost, work_pure_result]; omega⟩

@[simp] theorem lookupWork_result {α : Type} (name : String) (table : List (String × α)) :
    (lookupWork name table).result = table.find? fun entry => entry.1 == name := (lookupLoop_eq name table).1

theorem catalogWidth_covers : ∀ entry ∈ wordTokens ++ punctuation, entry.1.utf8ByteSize ≤ catalogWidth := by
  decide

theorem lookupWork_cost {α : Type} (name : String) (table : List (String × α)) :
    (lookupWork name table).cost ≤ 9 * table.length := by
  simpa [lookupWork] using (lookupLoop_eq name table).2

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

@[inline] private def digitsStep (radix : Radix) :
    (s : Nat × List Nat × List Nat) → WorkM (WorkLoop.Next (·.2.1.length) s (Option (List Nat × List Nat)))
  | (_, [], acc) => do
    let digits ← WorkM.reverse acc
    return .inl (some (digits, []))
  | (budget, c :: cs, acc) => do
    WorkM.charge 1
    if BaseDigit radix c then
      match budget with
      | 0 => return .inl none
      | budget + 1 => return .inr ⟨(budget, cs, c :: acc), Nat.lt_succ_self _⟩
    else
      let digits ← WorkM.reverse acc
      return .inl (some (digits, c :: cs))

private def digitsLoop (radix : Radix) (budget : Nat) (input acc : List Nat) :
    WorkM (Option (List Nat × List Nat)) :=
  WorkLoop.run _ (digitsStep radix) (budget, input, acc)

def boundedDigitsWork (radix : Radix) (budget : Nat) (input : List Nat) :
    WorkM (Option (List Nat × List Nat)) := digitsLoop radix budget input []

/-- What the digit scan may cost: two units for each digit and one for the scalar after them, and for a
run over the budget one for each scalar of the input. -/
def digitUnits (length : Nat) : Option (List Nat × List Nat) → Nat
  | some out => 2 * out.1.length + 1
  | none => length

private theorem digitsLoop_eq (radix : Radix) (budget : Nat) (input acc : List Nat) :
    (digitsLoop radix budget input acc).result =
        (boundedDigits radix budget input).map (fun out => (acc.reverse ++ out.1, out.2)) ∧
      (digitsLoop radix budget input acc).cost ≤
        (if (boundedDigits radix budget input).isSome then acc.length else 0) +
          digitUnits input.length (boundedDigits radix budget input) := by
  induction input generalizing budget acc with
  | nil =>
    obtain ⟨same, cost⟩ := WorkLoop.run_step _ (digitsStep radix) (budget, [], acc)
    unfold digitsLoop
    rw [same, cost]
    cases budget <;>
      simp [digitsStep, boundedDigits, digitUnits, work_bind_result, work_bind_cost, work_pure_result,
        work_pure_cost]
  | cons c cs ih =>
    unfold digitsLoop at *
    rw [WorkLoop.run_eq]
    by_cases digit : BaseDigit radix c
    · cases budget with
      | zero =>
        simp only [digitsStep, boundedDigits, digit, ↓reduceIte, work_bind_result, work_bind_cost,
          work_pure_result, work_pure_cost, WorkM.charge_cost, Sum.elim_inl]
        exact ⟨rfl, by simp only [digitUnits, List.length_cons]; omega⟩
      | succ budget =>
        obtain ⟨same, cost⟩ := ih budget (c :: acc)
        simp only [digitsStep, boundedDigits, digit, ↓reduceIte, work_bind_result, work_bind_cost,
          work_pure_result, work_pure_cost, WorkM.charge_cost, Sum.elim_inr]
        rw [same]
        refine ⟨by cases boundedDigits radix budget cs <;> simp, ?_⟩
        refine Nat.le_trans (Nat.add_le_add_left cost 1) ?_
        cases boundedDigits radix budget cs <;> simp [digitUnits] <;> omega
    · cases budget <;>
        simp [digitsStep, boundedDigits, digit, digitUnits, work_bind_result, work_bind_cost, work_pure_result,
          work_pure_cost] <;> omega

@[simp] theorem boundedDigitsWork_result (radix : Radix) (budget : Nat) (input : List Nat) :
    (boundedDigitsWork radix budget input).result = boundedDigits radix budget input := by
  rw [boundedDigitsWork, (digitsLoop_eq radix budget input []).1]
  cases boundedDigits radix budget input <;> rfl

theorem boundedDigitsWork_cost (radix : Radix) (budget : Nat) (input : List Nat) :
    (boundedDigitsWork radix budget input).cost ≤
      digitUnits input.length (boundedDigits radix budget input) := by
  simpa [boundedDigitsWork] using (digitsLoop_eq radix budget input []).2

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

/-- One cell of a spelling's trial: a unit for each cell compared. -/
@[inline] private def prefixRestStep :
    (s : List Nat × List Nat) → WorkM (WorkLoop.Next (·.1.length) s (Option (List Nat)))
  | ([], input) => pure (.inl (some input))
  | (_ :: _, []) => do
    WorkM.charge 1
    return .inl none
  | (a :: token, b :: input) => do
    WorkM.charge 1
    if a = b then return .inr ⟨(token, input), Nat.lt_succ_self _⟩ else return .inl none

/-- Whether `token` begins `input`, and the input after it. -/
def prefixRestWork (token input : List Nat) : WorkM (Option (List Nat)) :=
  WorkLoop.run _ prefixRestStep (token, input)

private theorem prefixRestWork_eq (token input : List Nat) :
    (prefixRestWork token input).result = prefixRest token input ∧
      (prefixRestWork token input).cost ≤ token.length := by
  induction token generalizing input with
  | nil =>
    obtain ⟨same, cost⟩ := WorkLoop.run_stop (step := prefixRestStep) (s := ([], input)) rfl
    exact ⟨same, Nat.le_of_eq cost⟩
  | cons a token ih =>
    cases input with
    | nil =>
      obtain ⟨same, cost⟩ := WorkLoop.run_stop (step := prefixRestStep) (s := (a :: token, [])) rfl
      exact ⟨same, by unfold prefixRestWork; rw [cost]; simp only [prefixRestStep, work_bind_cost,
        WorkM.charge_cost, work_pure_cost, List.length_cons]; omega⟩
    | cons b input =>
      obtain ⟨same, cost⟩ := WorkLoop.run_step _ prefixRestStep (a :: token, b :: input)
      unfold prefixRestWork
      rw [same, cost]
      by_cases equal : a = b
      · obtain ⟨same', cost'⟩ := ih input
        unfold prefixRestWork at same' cost'
        simp only [prefixRestStep, equal, ↓reduceIte, work_bind_result, work_bind_cost, WorkM.charge_cost,
          work_pure_result, work_pure_cost, prefixRest, List.length_cons]
        exact ⟨same', by omega⟩
      · simp only [prefixRestStep, equal, ↓reduceIte, work_bind_result, work_bind_cost, WorkM.charge_cost,
          work_pure_result, work_pure_cost, prefixRest, List.length_cons]
        exact ⟨trivial, by omega⟩

@[simp] theorem prefixRestWork_result (token input : List Nat) :
    (prefixRestWork token input).result = prefixRest token input :=
  (prefixRestWork_eq token input).1

theorem prefixRestWork_cost (token input : List Nat) : (prefixRestWork token input).cost ≤ token.length :=
  (prefixRestWork_eq token input).2

/-- Whether the first cells are both there and differ: one test, which ends most trials. -/
private def headsDiffer : List Nat → List Nat → Bool
  | a :: _, b :: _ => a != b
  | _, _ => false

/-- One spelling of the table: two tests, the trial of the spelling, and when two matches are kept, both
measured. -/
@[inline] private def matchStep (input : List Nat) :
    (s : List (List Nat) × Option (List Nat × List Nat)) →
      WorkM (WorkLoop.Next (·.1.length) s (Option (List Nat × List Nat)))
  | ([], best) => pure (.inl best)
  | (token :: table, best) => do
    WorkM.charge 2
    if headsDiffer token input then return .inr ⟨(table, best), Nat.lt_succ_self _⟩
    else
      let trial ← prefixRestWork token input
      match trial, token with
      | none, _ | some _, [] => return .inr ⟨(table, best), Nat.lt_succ_self _⟩
      | some rest, _ :: _ =>
        match best with
        | none => return .inr ⟨(table, some (token, rest)), Nat.lt_succ_self _⟩
        | some other =>
          let mine ← lengthWork token
          let width ← lengthWork other.1
          return .inr ⟨(table, if mine < width then some other else some (token, rest)), Nat.lt_succ_self _⟩

/-- Try every spelling of the table, keeping the longest so far, the later of two as long. -/
private def matchLoop (input : List Nat) (table : List (List Nat)) (best : Option (List Nat × List Nat)) :
    WorkM (Option (List Nat × List Nat)) :=
  WorkLoop.run _ (matchStep input) (table, best)

def longestMatchAuxWork (input : List Nat) (table : List (List Nat)) :
    WorkM (Option (List Nat × List Nat)) := matchLoop input table none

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
    (short : ∀ found, best = some found → found.1.length ≤ widest) :
    (matchLoop input table best).result = longer best (longestMatchAux input table) ∧
      (matchLoop input table best).cost ≤ (3 * widest + 2) * table.length := by
  induction table generalizing best with
  | nil => cases best <;> exact ⟨(WorkLoop.run_stop rfl).1, Nat.le_of_eq (WorkLoop.run_stop rfl).2⟩
  | cons token table ih =>
    have tail : ∀ other ∈ table, other.length ≤ widest :=
      fun other member => bounded other (List.mem_cons_of_mem _ member)
    have head := bounded token List.mem_cons_self
    have trial := prefixRestWork_cost token input
    obtain ⟨same, cost⟩ := WorkLoop.run_step _ (matchStep input) (token :: table, best)
    unfold matchLoop at *
    rw [same, cost]
    have skip (paid : Nat) (few : paid ≤ 2 + widest)
        (none' : longestMatchAux input (token :: table) = longestMatchAux input table) :
        (WorkLoop.run _ (matchStep input) (table, best)).result = longer best (longestMatchAux input (token :: table)) ∧
          paid + (WorkLoop.run _ (matchStep input) (table, best)).cost ≤
            (3 * widest + 2) * (token :: table).length := by
      obtain ⟨same, cost⟩ := ih tail best short
      refine ⟨same.trans (by rw [none']), ?_⟩
      simp only [List.length_cons, Nat.mul_succ]
      omega
    simp only [matchStep, work_bind_result, work_bind_cost, WorkM.charge_cost]
    by_cases differ : headsDiffer token input = true
    · simp only [differ, ↓reduceIte, work_pure_result, work_pure_cost]
      refine skip _ (by omega) ?_
      cases token with
      | nil => cases differ
      | cons a token =>
        cases input with
        | nil => cases differ
        | cons b input =>
          have other : a ≠ b := by simpa [headsDiffer] using differ
          simp [longestMatchAux, prefixRest, other]
    · simp only [differ, Bool.false_eq_true, ↓reduceIte, work_bind_result, work_bind_cost, prefixRestWork_result]
      cases found : prefixRest token input with
      | none =>
        simp only [work_pure_result, work_pure_cost]
        exact skip _ (by omega) (by simp [longestMatchAux, found])
      | some rest =>
        cases token with
        | nil =>
          simp only [work_pure_result, work_pure_cost]
          exact skip _ (by omega) (by simp [longestMatchAux, found])
        | cons a token =>
          have first : longestMatchAux input ((a :: token) :: table) =
              longer (some (a :: token, rest)) (longestMatchAux input table) := by
            simp only [longestMatchAux, found]
            cases longestMatchAux input table <;> simp [longer]
          have keep (next : Option (List Nat × List Nat))
              (short' : ∀ found, next = some found → found.1.length ≤ widest)
              (picked : next = longer best (some (a :: token, rest))) (paid : Nat) (few : paid ≤ 2 + 3 * widest) :
              (WorkLoop.run _ (matchStep input) (table, next)).result =
                  longer best (longestMatchAux input ((a :: token) :: table)) ∧
                paid + (WorkLoop.run _ (matchStep input) (table, next)).cost ≤
                  (3 * widest + 2) * ((a :: token) :: table).length := by
            obtain ⟨same, cost⟩ := ih tail next short'
            refine ⟨same.trans (by rw [first, picked, longer_assoc]), ?_⟩
            simp only [List.length_cons, Nat.mul_succ] at *
            omega
          cases best with
          | none =>
            simp only [work_pure_result, work_pure_cost]
            exact keep _ (fun _ same => by cases same; exact head) rfl _ (by omega)
          | some other =>
            have small := short other rfl
            simp only [work_bind_result, work_bind_cost, work_pure_result, work_pure_cost, lengthWork_result,
              lengthWork_cost]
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
  exact (matchLoop_eq input table widths none nofun).1

theorem longestMatchAuxWork_cost {widest : Nat} (input : List Nat) (table : List (List Nat))
    (bounded : ∀ token ∈ table, token.length ≤ widest) :
    (longestMatchAuxWork input table).cost ≤ (3 * widest + 2) * table.length := by
  simpa [longestMatchAuxWork] using (matchLoop_eq input table bounded none nofun).2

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

/-- From the input, the consumed (`raw`) and decoded (`acc`) scalars so far, both reversed, and the number
consumed. -/
@[inline] private def stringStep :
    (s : List Nat × List Nat × List Nat × Nat) →
      WorkM (WorkLoop.Next (·.1.length) s (Except (StringError × Nat) (List Nat × List Nat × List Nat)))
  | ([], _, _, consumed) => do
    WorkM.charge 1
    return .inl (.error (.unterminated, consumed))
  | (34 :: rest, raw, acc, _) => do
    WorkM.charge 1
    let taken ← WorkM.reverse (34 :: raw)
    let decoded ← WorkM.reverse acc
    return .inl (.ok (taken, decoded, rest))
  | (92 :: escaped :: input, raw, acc, consumed) => do
    WorkM.charge 2
    match decodeEscape escaped with
    | some decoded =>
      return .inr ⟨(input, escaped :: 92 :: raw, decoded :: acc, consumed + 2),
        Nat.lt_succ_of_lt (Nat.lt_succ_self _)⟩
    | none => return .inl (.error (.invalidEscape escaped, consumed + 1))
  | (92 :: [], _, _, consumed) => do
    WorkM.charge 2
    return .inl (.error (.unterminated, consumed + 1))
  | (c :: input, raw, acc, consumed) => do
    WorkM.charge 1
    if ForbiddenRaw c then return .inl (.error (.rawForbidden c, consumed))
    else return .inr ⟨(input, c :: raw, c :: acc, consumed + 1), Nat.lt_succ_self _⟩

private def stringLoop (cs raw acc : List Nat) (consumed : Nat) :
    WorkM (Except (StringError × Nat) (List Nat × List Nat × List Nat)) :=
  WorkLoop.run _ stringStep (cs, raw, acc, consumed)

def stringBodyWork (cs : List Nat) : WorkM (Except (StringError × Nat) (List Nat × List Nat × List Nat)) :=
  stringLoop cs [] [] 0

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

private theorem stringShifted (raw acc raw' : List Nat) (c consumed length cost : Nat)
    (some' : 1 ≤ raw'.length) (scanned : Except (StringError × Nat) (List Nat × List Nat × List Nat))
    (small : cost ≤ raw'.length + heldUnits (raw'.length + raw.length + (acc.length + 1)) scanned +
      stringScanUnits length scanned) :
    stringShift (raw'.reverse ++ raw) (c :: acc) (consumed + raw'.length) scanned =
        stringShift raw acc consumed (stringPrepend raw' c scanned) ∧
      cost ≤ heldUnits (raw.length + acc.length) (stringPrepend raw' c scanned) +
        stringScanUnits (raw'.length + length) (stringPrepend raw' c scanned) := by
  cases scanned with
  | error e =>
    simp only [heldUnits, stringScanUnits, stringShift, stringPrepend, Nat.add_assoc] at *
    exact ⟨trivial, by omega⟩
  | ok out =>
    simp only [heldUnits, stringScanUnits, stringShift, stringPrepend, List.length_append] at *
    exact ⟨by simp, by omega⟩

private theorem stringLoop_eq (cs raw acc : List Nat) (consumed : Nat) :
    (stringLoop cs raw acc consumed).result = stringShift raw acc consumed (stringBody cs) ∧
      (stringLoop cs raw acc consumed).cost ≤
        heldUnits (raw.length + acc.length) (stringBody cs) + stringScanUnits cs.length (stringBody cs) := by
  induction cs using stringBody.induct generalizing raw acc consumed with
  | case1 | case5 =>
    unfold stringLoop
    rw [(WorkLoop.run_step _ stringStep _).1, (WorkLoop.run_step _ stringStep _).2]
    simp [stringStep, stringBody, stringShift, heldUnits, stringScanUnits, work_bind_result, work_bind_cost,
      work_pure_result, work_pure_cost]
  | case2 rest =>
    unfold stringLoop
    rw [(WorkLoop.run_step _ stringStep _).1, (WorkLoop.run_step _ stringStep _).2]
    simp only [stringStep, stringBody, stringShift, heldUnits, stringScanUnits, work_bind_result, work_bind_cost,
      work_pure_result, work_pure_cost, WorkM.reverse_result, WorkM.reverse_cost, WorkM.charge_cost,
      List.reverse_cons, List.append_nil, List.length_cons, List.length_nil]
    exact ⟨trivial, by omega⟩
  | case3 escaped input decoded found ih =>
    obtain ⟨same, cost⟩ := ih (escaped :: 92 :: raw) (decoded :: acc) (consumed + 2)
    unfold stringLoop at *
    rw [(WorkLoop.run_step _ stringStep _).1, (WorkLoop.run_step _ stringStep _).2]
    simp only [stringStep, stringBody, found, work_bind_result, work_bind_cost, work_pure_result, work_pure_cost,
      WorkM.charge_cost]
    obtain ⟨shifted, small⟩ := stringShifted raw acc [92, escaped] decoded consumed input.length _
      (Nat.succ_pos _) (stringBody input) (Nat.le_trans (Nat.add_le_add_left cost 2) (by
        cases stringBody input <;> simp only [heldUnits, List.length_cons, List.length_nil] <;> omega))
    have length : [92, escaped].length + input.length = (92 :: escaped :: input).length := by simp; omega
    rw [length] at small
    exact ⟨same.trans shifted, small⟩
  | case4 escaped input absent =>
    unfold stringLoop
    rw [(WorkLoop.run_step _ stringStep _).1, (WorkLoop.run_step _ stringStep _).2]
    simp only [stringStep, stringBody, absent, stringShift, heldUnits, stringScanUnits, work_bind_result,
      work_bind_cost, work_pure_result, work_pure_cost, WorkM.charge_cost]
    exact ⟨trivial, by omega⟩
  | case6 c input notQuote notEscape notEnd forbidden =>
    have unfolded : stringStep (c :: input, raw, acc, consumed) =
        (do WorkM.charge 1; return .inl (.error (.rawForbidden c, consumed))) := by
      cases input <;> simp [stringStep, forbidden]
    have refused : stringBody (c :: input) = .error (.rawForbidden c, 0) := by
      cases input <;> simp [stringBody, forbidden]
    unfold stringLoop
    rw [(WorkLoop.run_step _ stringStep _).1, (WorkLoop.run_step _ stringStep _).2, unfolded, refused]
    exact ⟨rfl, by
      simp only [heldUnits, stringScanUnits, work_bind_cost, work_bind_result, work_pure_cost, work_pure_result,
        WorkM.charge_cost]; omega⟩
  | case7 c input notQuote notEscape notEnd allowed ih =>
    have unfolded : stringStep (c :: input, raw, acc, consumed) =
        (do WorkM.charge 1; return .inr ⟨(input, c :: raw, c :: acc, consumed + 1), Nat.lt_succ_self _⟩) := by
      cases input <;> simp [stringStep, allowed]
    have scanned : stringBody (c :: input) = stringPrepend [c] c (stringBody input) := by
      cases input <;> simp [stringBody, allowed]
    obtain ⟨same, cost⟩ := ih (c :: raw) (c :: acc) (consumed + 1)
    unfold stringLoop at *
    rw [(WorkLoop.run_step _ stringStep _).1, (WorkLoop.run_step _ stringStep _).2, unfolded, scanned]
    simp only [work_bind_result, work_bind_cost, work_pure_result, work_pure_cost, WorkM.charge_cost]
    obtain ⟨shifted, small⟩ := stringShifted raw acc [c] c consumed input.length _
      (Nat.succ_pos _) (stringBody input) (Nat.le_trans (Nat.add_le_add_left cost 1) (by
        cases stringBody input <;> simp only [heldUnits, List.length_cons, List.length_nil] <;> omega))
    have length : [c].length + input.length = (c :: input).length := by simp; omega
    rw [length] at small
    exact ⟨same.trans shifted, small⟩

@[simp] theorem stringBodyWork_result (cs : List Nat) : (stringBodyWork cs).result = stringBody cs := by
  rw [stringBodyWork, (stringLoop_eq cs [] [] 0).1]
  cases stringBody cs with
  | error => simp [stringShift]
  | ok => simp [stringShift]

theorem stringBodyWork_cost (cs : List Nat) :
    (stringBodyWork cs).cost ≤ stringScanUnits cs.length (stringBody cs) := by
  have cost := (stringLoop_eq cs [] [] 0).2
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

/-- One step of the production loop over the source. Four units for each step: its tests, its position and
its piece. -/
@[inline] def tokensStep (spell : StringSpelling) (fileId : ConcreteSpec.Core.FileId) :
    (s : Nat × List Nat × Position × Bool × List Piece) →
      WorkM (WorkLoop.Next (·.1) s (Except Refusal (List Piece)))
  | (_, [], _, _, acc) => do
    let pieces ← WorkM.reverse acc
    return .inl (.ok pieces)
  | (0, _ :: _, _, _, _) => pure (.inl (.error (.internal "lexer exhausted its progress bound")))
  | (fuel + 1, c :: cs, pos, comment, acc) => do
    WorkM.charge 4
    if comment && c != 10 && c != 13 then
      if decide (CommentRaw c) then
        let stop := pos.advance c
        return .inr ⟨(fuel, cs, stop, true, extendComment fileId pos stop acc), Nat.lt_succ_self _⟩
      else return .inl (.error (lexFailure fileId pos (c :: cs) .comment))
    else if whitespace? c then
      let stop := pos.advance c
      return .inr ⟨(fuel, cs, stop, false, recordSpace fileId pos stop acc), Nat.lt_succ_self _⟩
    else
      match c :: cs with
      | 47 :: 47 :: rest =>
        let stop := (pos.advance 47).advance 47
        return .inr ⟨(fuel, rest, stop, true, .lineComment (pos.span stop fileId) :: acc), Nat.lt_succ_self _⟩
      | input =>
        match ← nextTokenWork spell fileId input pos with
        | .error refusal => return .inl (.error refusal)
        | .ok (value, lexeme, rest) =>
          let stop ← foldlWork Position.advance pos lexeme
          return .inr ⟨(fuel, rest, stop, false, .token value (pos.span stop fileId) :: acc), Nat.lt_succ_self _⟩

/-- The production loop over the source. The step is a closure that gives `tokensStep` all its arguments:
the front end's audit refuses a carrier of a charge (`spell`) in a partial application, and reads this
closure's call instead (`scripts/checks/compiler/ssa_metering.lean`, `auditCharges` and `auditSteps`). -/
def tokensLoop (spell : StringSpelling) (fileId : ConcreteSpec.Core.FileId) (fuel : Nat) (input : List Nat)
    (pos : Position) (comment : Bool) (acc : List Piece) : WorkM (Except Refusal (List Piece)) :=
  WorkLoop.run _ (fun s => tokensStep spell fileId s) (fuel, input, pos, comment, acc)

/-- The loop with its step applied to `spell` and `fileId` alone, which the proofs read. -/
theorem tokensLoop_eq (spell : StringSpelling) (fileId : ConcreteSpec.Core.FileId) (fuel : Nat)
    (input : List Nat) (pos : Position) (comment : Bool) (acc : List Piece) :
    tokensLoop spell fileId fuel input pos comment acc =
      WorkLoop.run _ (tokensStep spell fileId) (fuel, input, pos, comment, acc) := rfl

theorem tokensLoop_result {spell : StringSpelling} (exact' : spell.Exact)
    (fileId : ConcreteSpec.Core.FileId) (fuel : Nat) (input : List Nat) (pos : Position)
    (comment : Bool) (acc : List Piece) :
    (tokensLoop spell fileId fuel input pos comment acc).result =
      tokens fileId fuel input pos comment acc := by
  induction fuel generalizing input pos comment acc with
  | zero =>
    rw [tokensLoop_eq, WorkLoop.run_eq]
    cases input <;> simp [tokensStep, tokens, work_bind_result, work_pure_result]
  | succ fuel ih =>
    simp only [tokensLoop_eq] at *
    rw [WorkLoop.run_eq]
    cases input with
    | nil => simp [tokensStep, tokens, work_bind_result, work_pure_result]
    | cons c cs =>
      simp only [tokensStep, tokens, work_bind_result]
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
              simp only [work_bind_result, work_pure_result, foldlWork_result, Sum.elim_inr]
              exact (ih ..).trans rfl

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
    match ← (tokensLoop spell fileId fuel cs {} false []).attach with
    | ⟨.error e, _⟩ => return .error e
    | ⟨.ok _, scanned⟩ => return .ok (.ofScan
        (by rw [← checkSourceWork_result]; exact listed ▸ decoded)
        (by rw [← tokensLoop_result exact', ← lengthWork_result]; exact counted ▸ scanned))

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
          rw [← tokensLoop_result exact', ← lengthWork_result]; exact found
        split
        · rename_i scanned'
          cases scanned.symm.trans scanned'
          rfl
        · rename_i scanned'
          cases scanned.symm.trans scanned'
      · rename_i pieces found _
        have scanned : tokens fileId cs.length cs {} false [] = .ok pieces := by
          rw [← tokensLoop_result exact', ← lengthWork_result]; exact found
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

/-- Retain a piece with the copies `pieceBytes` counts, and put it in its run. -/
@[inline] private def retainStep (stream : LosslessStream) :
    (s : List {piece // piece ∈ stream.pieces} × Runs) → WorkM (WorkLoop.Next (·.1.length) s Runs)
  | ([], runs) => pure (.inl runs)
  | (piece :: rest, runs) => do
    WorkM.charge (1 + pieceBytes piece.val)
    return .inr ⟨(rest, runs.prepend (retainPiece stream piece)), Nat.lt_succ_self _⟩

/-- Retain the pieces, last first. -/
private def retainLoop (stream : LosslessStream) (pieces : List {piece // piece ∈ stream.pieces}) (runs : Runs) :
    WorkM Runs :=
  WorkLoop.run _ (retainStep stream) (pieces, runs)

@[inline] private def entriesStep :
    (s : List (List RawPiece × RetainedToken) × Array RetainedToken × Array (Array RawPiece)) →
      WorkM (WorkLoop.Next (·.1.length) s (Array RetainedToken × Array (Array RawPiece)))
  | ([], tokens, trivia) => pure (.inl (tokens, trivia))
  | (entry :: rest, tokens, trivia) => do
    WorkM.charge 1
    let before ← toArrayWork entry.1
    return .inr ⟨(rest, tokens.push entry.2, trivia.push before), Nat.lt_succ_self _⟩

/-- The tokens and the trivia before each, into two arrays whose capacity is reserved. -/
private def entriesLoop (entries : List (List RawPiece × RetainedToken)) (tokens : Array RetainedToken)
    (trivia : Array (Array RawPiece)) : WorkM (Array RetainedToken × Array (Array RawPiece)) :=
  WorkLoop.run _ entriesStep (entries, tokens, trivia)

def Runs.streamWork (runs : Runs) (source : Source) : WorkM ConcreteSpec.StageInterface.TokenStream := do
  let count ← lengthWork runs.entries
  let (tokens, trivia) ← entriesLoop runs.entries (Array.emptyWithCapacity count)
    (Array.emptyWithCapacity (count + 1))
  let last ← toArrayWork runs.trailing
  return ⟨source, tokens, trivia.push last⟩

/-- `retain` with its charge. Pairing the pieces with their membership is a cast. -/
def retainWork (source : Source) (stream : LosslessStream) :
    WorkM ConcreteSpec.StageInterface.TokenStream := do
  let pieces ← WorkM.reverse stream.pieces.attach
  let runs ← retainLoop stream pieces ⟨[], []⟩
  runs.streamWork source

private theorem retainLoop_eq (stream : LosslessStream) (pieces : List {piece // piece ∈ stream.pieces})
    (runs : Runs) :
    (retainLoop stream pieces runs).result =
        pieces.foldl (fun runs piece => runs.prepend (retainPiece stream piece)) runs ∧
      (retainLoop stream pieces runs).cost = pieces.length + (pieces.map fun piece => pieceBytes piece.val).sum := by
  induction pieces generalizing runs with
  | nil => exact WorkLoop.run_stop rfl
  | cons piece rest ih =>
    obtain ⟨same, cost⟩ := ih (runs.prepend (retainPiece stream piece))
    unfold retainLoop at *
    rw [WorkLoop.run_eq]
    simp only [retainStep, work_bind_result, work_bind_cost, work_pure_result, work_pure_cost, WorkM.charge_cost,
      Sum.elim_inr, List.length_cons, List.map_cons, List.sum_cons, List.foldl_cons]
    exact ⟨same, by omega⟩

private theorem entriesLoop_eq (entries : List (List RawPiece × RetainedToken)) (tokens : Array RetainedToken)
    (trivia : Array (Array RawPiece)) :
    (entriesLoop entries tokens trivia).result =
        (tokens ++ (entries.map Prod.snd).toArray, trivia ++ (entries.map (List.toArray ∘ Prod.fst)).toArray) ∧
      (entriesLoop entries tokens trivia).cost = entries.length + 2 * (entries.map fun entry => entry.1.length).sum := by
  induction entries generalizing tokens trivia with
  | nil =>
    unfold entriesLoop
    rw [(WorkLoop.run_step _ entriesStep _).1, (WorkLoop.run_step _ entriesStep _).2]
    simp [entriesStep, work_pure_result, work_pure_cost]
  | cons entry rest ih =>
    obtain ⟨same, cost⟩ := ih (tokens.push entry.2) (trivia.push entry.1.toArray)
    unfold entriesLoop at *
    rw [WorkLoop.run_eq]
    simp only [entriesStep, work_bind_result, work_bind_cost, work_pure_result, work_pure_cost, WorkM.charge_cost,
      toArrayWork_result, toArrayWork_cost, Sum.elim_inr, List.length_cons, List.map_cons, List.sum_cons]
    exact ⟨by simp [same], by omega⟩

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
