import Concrete.Interfaces.Carriers

/-- Production SSA checker budget in metered steps. The largest measured
stage-5 benchmark used 6,684,157 steps. See docs/compiler/STAGE_INTERFACES.md. -/
def Concrete.Interfaces.Profile.defaultMaxSSAWork : Nat := 16777216
