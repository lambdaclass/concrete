import Concrete.Premises

open Concrete.Premises

-- Project the expected receipt from the catalog without running the native producer.
#eval runtimePremises.forM fun premise => IO.println premise.line
