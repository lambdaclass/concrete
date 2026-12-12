import Concrete.Premises
import Concrete.CheckAnswer

open Concrete.Premises

/-- Write the expected runtime receipt, projected from the catalog without running the native
producer, to the file named by the one argument. Usage:
`lake lean scripts/checks/compiler/runtime_premises.lean -- --run scripts/checks/compiler/runtime_premises.lean OUT` -/
def write : List String → IO UInt32
  | [out] => do
    if runtimePremises.isEmpty then
      IO.eprintln "runtime_premises: the catalog selects no runtime premise"
      return 1
    IO.FS.writeFile out runtimeReceipt
    return 0
  | _ => do
    IO.eprintln "usage: runtime_premises.lean OUT"
    return 2

/-- `write`, its status reported as the helper's answer (`Concrete.CheckAnswer`). -/
def main (args : List String) : IO UInt32 := do
  Concrete.CheckAnswer.report (← write args)
