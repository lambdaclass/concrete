import Concrete

/-!
Prints the rows of STAGE_INTERFACES.md's trusted-base table from the registry
(`Concrete.Premises.all`, `Premise.tableRow`), for `scripts/checks/compiler/slice0_trusted_base.sh`. PROVISIONAL.
-/

#eval do
  for p in Concrete.Premises.all do
    IO.println p.tableRow
