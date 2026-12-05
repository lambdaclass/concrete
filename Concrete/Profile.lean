import Concrete.Interfaces.Carriers

/-- Fixed production SSA checker budget. The 128-function checked-add
benchmark uses about 21 million ticks. See docs/compiler/STAGE_INTERFACES.md. -/
def Concrete.Interfaces.Profile.defaultMaxSSAWork : Nat := 64_000_000
