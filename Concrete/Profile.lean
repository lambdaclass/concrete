import Concrete.Interfaces.Carriers

/-- Provisional SSA validator budget in checker steps for production profiles.
Step 5 will set this value from measurements of the production checker. -/
def Concrete.Interfaces.Profile.defaultMaxSSAWork : Nat := 1000000
