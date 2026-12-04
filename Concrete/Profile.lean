import Concrete.Interfaces.Carriers

/-- Production SSA checker budget in metered steps. The largest measured
stage-5 benchmark used 600,642 steps. See docs/compiler/STAGE_INTERFACES.md. -/
def Concrete.Interfaces.Profile.defaultMaxSSAWork : Nat := 2097152
