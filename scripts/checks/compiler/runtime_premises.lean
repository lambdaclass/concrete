import Concrete.Premises

open Concrete.Premises

/-- Write the expected runtime receipt, projected from the catalog without running the native
producer, to the file named by the one argument. Usage:
`lake lean scripts/checks/compiler/runtime_premises.lean -- --run scripts/checks/compiler/runtime_premises.lean OUT` -/
def main : List String → IO UInt32
  | [out] => do
    if runtimePremises.isEmpty then
      IO.eprintln "runtime_premises: the catalog selects no runtime premise"
      return 1
    IO.FS.writeFile out runtimeReceipt
    return 0
  | _ => do
    IO.eprintln "usage: runtime_premises.lean OUT"
    return 2
