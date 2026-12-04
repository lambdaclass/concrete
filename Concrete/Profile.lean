import Concrete.Interfaces.Carriers

/-- Production SSA checker budget in metered steps. The largest measured
stage-5 benchmark used 462,729 steps. See docs/compiler/STAGE_INTERFACES.md. -/
def Concrete.Interfaces.Profile.defaultMaxSSAWork : Nat := 1048576
