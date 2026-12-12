import Lean.Elab.Command
import Concrete.Premises

/-!
Printer for the slice-0 trusted-base golden (`scripts/checks/compiler/slice0_trusted_base.sh`, README gate
9). The gate compares its premise projection with the built `concrete facts` command.

`lake env lean scripts/checks/compiler/slice0_trusted_base.lean` prints `Concrete.Premises.report` of the
headline theorems: every open premise of the registry, each theorem's axioms, and each axiom's type.
It imports the registry module alone: every headline theorem is named in `Concrete.Premises`, so its
import closure holds them, and the gate elaborates nothing the report does not read (importing the
`Concrete` library root made the gate build the whole compiler library, the native-image checker
included, before printing).
-/

open Lean Elab Command Concrete.Premises in
#eval show CommandElabM Unit from do
  for l in ← liftCoreM (report theorems) do
    IO.println l
