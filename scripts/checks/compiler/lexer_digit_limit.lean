import Concrete.Driver.Registry
import Concrete.CheckAnswer

open Concrete ConcreteSpec.Surface0

def main : IO UInt32 := Concrete.CheckAnswer.check do
  let limit := Lex.integerDigitLimit
  let digits := String.ofList (List.replicate limit '0')
  -- A malformed suffix at the boundary is syntax. Prefix and suffix consume no digit budget.
  match Lex.lex ("0x" ++ digits ++ "u8").toUTF8 with
  | .ok [⟨.integer 0 .hexadecimal (some .u8), _⟩] => pure ()
  | _ => Concrete.CheckAnswer.fail ("the digit limit rejected an integer exactly at the bound")
  match Lex.lex ("0x" ++ digits ++ "gSuffix").toUTF8 with
  | .error (.source (.lexical (.integer (.invalidSuffix _)) _)) => pure ()
  | _ => Concrete.CheckAnswer.fail ("expected a malformed suffix at the digit bound")
  -- An earlier decimal leading zero wins even when the run also exceeds the budget.
  let leadingZero := Refusal.source (.lexical (.integer .leadingZero) ⟨10, 11, 2, 2, ⟨0⟩⟩)
  unless Lex.lex ("// note\r\n" ++ digits ++ "0bad").toUTF8 == .error leadingZero do
    Concrete.CheckAnswer.fail ("the later digit limit hid a leading zero")

  -- These are otherwise valid digit runs, with and without a radix prefix.
  for (radixPrefix, digit) in [("", '7'), ("0b", '1'), ("0o", '7'), ("0x", 'f')] do
    let source := ("// note\r\n" ++ radixPrefix ++ String.ofList (List.replicate (limit + 1) digit)).toUTF8
    let offset := 9 + radixPrefix.utf8ByteSize + limit
    let expected := Refusal.source (.lexical (.digitLimit limit) ⟨offset, offset + 1, 2, offset - 8, ⟨0⟩⟩)
    -- The checked route of the pipeline `concrete build` runs, with its refusal map.
    let compiled := Driver.loadRun .lcb (Driver.production (Driver.productionProfile .lcb .x86_64Linux Concrete.Driver.productionSSAWork Concrete.Driver.productionImageStackBytes))
      .checked "digit-limit.con" source
    match Lex.lexLossless source, compiled with
    | .error lexer, .error compiler =>
      unless lexer == expected && compiler == expected && compiler.code == "RESOURCE" &&
          compiler.exitCode == 2 &&
          compiler.message == s!"integer digit at byte {offset} exceeds limit {limit}" do
        Concrete.CheckAnswer.fail (s!"wrong resource refusal for radix prefix {repr radixPrefix}")
    | _, _ => Concrete.CheckAnswer.fail (s!"expected both stages to refuse radix prefix {repr radixPrefix}")
