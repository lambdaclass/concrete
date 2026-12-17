import Concrete.Driver.RefusalWork

/-!
# Controls of the charged refusal work (ISS-0124, ISS-0200, ISS-0202)

Each control runs the production chain (`Concrete.Driver.run`) and the charged front end
(`Concrete.Driver.RefusalWork.frontEndWork`) on the same source, by compiled evaluation:

* one refusal at each front-end stage, on both routes: the same failure from both, constructor and payload
  (`sameFailure`), with every stage's computed charge;
* a family of growing files for each stage, within `refusalBound`: where the bound is linear, doubling
  the file at most doubles the total charge, and for the Core checker it more than doubles that stage's
  charge at each size run here (ISS-0202);
* the string arm before ISS-0200 (`Lex.rescanSpell`), planted in the same lexer: same tokens, and a charge
  over the lexer's linear bound on the family of empty strings, where the production arm stays under it.
-/

namespace ConcreteChecks.StageInterfaces.RefusalWork

open Concrete Concrete.Interfaces Concrete.Driver Concrete.Driver.RefusalWork
open ConcreteSpec.StageInterface

private def profile : Profile := productionProfile .lcb .x86_64Linux productionSSAWork productionImageStackBytes

private def sourceOf (text : String) : Source := Parse.sourceOfBytes text.toUTF8

deriving instance DecidableEq for LexRefusal, ElabRefusal, BridgeRefusal, ConcreteSpec.Admission.Refusal,
  AdmissionFailure

/-- Equality of the failures a front end reports: the constructor and its whole payload. The unchecked
route reports the preparation's and the Core checker's failures as stage failures of admission; any other
failure comes from a later stage or a pass and equals nothing here. -/
private def sameFailure : Failure → Failure → Bool
  | .lex a, .lex b => a == b
  | .parse a, .parse b => a == b
  | .elaborate a, .elaborate b => a == b
  | .admission a, .admission b => a == b
  | .stage (.admission a), .stage (.admission b) => a == b
  | _, _ => false

-- The comparison tells apart failures that cite one source cause, or none, on different routes or payloads.
#guard
  let cause := RefusalCause.lexical .character ⟨0, 1, 1, 1, ⟨0⟩⟩
  (Failure.admission (.refused cause)).sourceCause == (Failure.stage (.admission (.refused cause))).sourceCause &&
    !sameFailure (.admission (.refused cause)) (.stage (.admission (.refused cause)))
#guard (Failure.elaborate (.sliceMismatch slice0 sliceOne)).sourceCause ==
    (Failure.elaborate (.sliceMismatch sliceOne slice0)).sourceCause &&
  !sameFailure (.elaborate (.sliceMismatch slice0 sliceOne)) (.elaborate (.sliceMismatch sliceOne slice0))

/-- The charged refusal's stage and charges, `none` if the front end accepts or if the production
run does not refuse with the same failure. -/
private def charges (route : Route) (source : Source) : Option (FrontStage × List Nat) :=
  match frontEndWork route source, run (production profile) route source with
  | some refusal, .error failure =>
    if sameFailure failure refusal.failure then
      some (refusal.stage, refusal.passed.map Prod.snd ++ [refusal.units])
    else none
  | _, _ => none

/-- Both routes give this stage and these charges. -/
private def refusesAt (source : Source) (stage : FrontStage) (units : List Nat) : Bool :=
  charges .checked source == some (stage, units) && charges .unchecked source == some (stage, units)

#guard refusesAt (sourceOf r#"fn main() -> u8 { return ""@; }"#) .lexer [1710]
#guard refusesAt (sourceOf r"fn main() -> u8 { return ; }") .parser [1869, 196]
-- The elaborator refuses a source of another slice; its other refusal needs a tree the parser does not build.
#guard refusesAt { sourceOf r"fn main() -> u8 { return 1; }" with slice := sliceOne } .elaborator [1949, 327, 3]
#guard refusesAt (sourceOf r"fn main() -> u8 { let Option: u8 = 1; return Option; }") .preparation [4140, 579, 139, 1181]
#guard refusesAt (sourceOf r"fn main() -> u8 { return 256; }") .coreChecker [2001, 331, 83, 7, 50]
#guard (frontEndWork .checked (sourceOf r"fn main() -> u8 { return 1; }")).isNone
#guard (frontEndWork .unchecked (sourceOf r"fn main() -> u8 { return 1; }")).isNone

/-! ## Families of growing files -/

/-- `0 + 0 + ... + 0` with `n + 1` operands. -/
private def zeros (n : Nat) : String := "0" ++ String.join (List.replicate n "+0")

private def strings (n : Nat) : Source := sourceOf (String.join (List.replicate n "\"\"") ++ "@")
private def unclosed (n : Nat) : Source := sourceOf (r"fn main() -> u8 { return " ++ zeros n)
private def otherSlice (n : Nat) : Source :=
  { sourceOf (r"fn main() -> u8 { return " ++ zeros n ++ r"; }") with slice := sliceOne }
private def unbound (n : Nat) : Source := sourceOf (r"fn main() -> u8 { return " ++ zeros n ++ r"+x; }")
private def tooWide (n : Nat) : Source := sourceOf (r"fn main() -> u8 { let x: u8 = " ++ zeros n ++ r"; return 256; }")

/-- The total charge of a refusal at this stage, within its bound. -/
private def total (stage : FrontStage) (route : Route) (source : Source) : Option Nat := do
  let (refused, units) ← charges route source
  if refused = stage ∧ units.sum ≤ refusalBound stage (projectSize source) then some units.sum else none

/-- Doubling the family's size at most doubles the total. -/
private def linear (stage : FrontStage) (family : Nat → Source) : Bool :=
  [Route.checked, .unchecked].all fun route => [64, 256, 1024].all fun n =>
    match total stage route (family n), total stage route (family (2 * n)) with
    | some small, some large => large ≤ 2 * small
    | _, _ => false

#guard linear .lexer strings
#guard linear .parser unclosed
#guard linear .elaborator otherSlice
#guard linear .preparation unbound

/-- The charge of the Core checker alone. -/
private def coreUnits (route : Route) (n : Nat) : Option Nat := do
  let _ ← total .coreChecker route (tooWide n)
  (← charges route (tooWide n)).2.getLast?

-- Doubling the sum more than doubles the Core checker's charge, by at least 7 units for each operand.
#guard [Route.checked, .unchecked].all fun route => [64, 256, 1024].all fun n =>
  match coreUnits route n, coreUnits route (2 * n) with
  | some small, some large => 2 * small + 7 * (2 * n) ≤ large
  | _, _ => false

/-! ## The planted rescan -/

/-- The charge of the registered lexer with the string arm before ISS-0200 in it. -/
private def rescanUnits (source : Source) : Nat := (Lex.lexStreamWith Lex.rescanSpell Lex.rescanSpell_exact source).cost

-- 2,001 bytes: the old arm's charge is over the lexer's bound (`Lex.lexStreamWork_cost`), the production arm's under.
#guard 658 * Lex.entryBytes (strings 1000) + 1 < rescanUnits (strings 1000)
#guard (Lex.lexStreamWork (strings 1000)).cost ≤ 658 * Lex.entryBytes (strings 1000) + 1

/-- The planted lexer's result is the production lexer's, so only its charge tells them apart. -/
example (source : Source) :
    (Lex.lexStreamWith Lex.rescanSpell Lex.rescanSpell_exact source).result = (Lex.lexStreamWork source).result := by
  simp only [Lex.lexStreamWith_result, Lex.lexStreamWork_result]

/-- No numerals repair the bound: with the old arm, some file of empty strings costs its scan alone more
than `refusal_work` allows the whole front end on a project of that file. -/
example (fileId : ConcreteSpec.Core.FileId) : ∃ k,
    refusalBound .lexer ((Lex.emptyStrings k).length + 1) <
      (Lex.tokensLoop Lex.rescanSpell fileId (Lex.emptyStrings k).length (Lex.emptyStrings k) {} false [] 0).cost := by
  obtain ⟨k, over⟩ := Lex.rescan_unbounded fileId 2500000 3000000
  refine ⟨k, Nat.lt_of_le_of_lt ?_ over⟩
  generalize (Lex.emptyStrings k).length = bytes
  change 2500000 * (bytes + 1) + 500000 ≤ _
  omega


end ConcreteChecks.StageInterfaces.RefusalWork
