import Concrete.Interfaces.Carriers

/-- Fixed production SSA checker budget. The 160-function checked-add gate
uses a 48 million tick ceiling. See scripts/checks/compiler/ssa_work_budget.sh. -/
def Concrete.Interfaces.Profile.defaultMaxSSAWork : Nat := 64_000_000
