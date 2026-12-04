import Concrete.Interfaces.Carriers

/-- Production SSA checker budget in metered steps. The largest measured
stage-5 benchmark used 2,249,920 steps. See docs/compiler/STAGE_INTERFACES.md. -/
def Concrete.Interfaces.Profile.defaultMaxSSAWork : Nat := 4500000
