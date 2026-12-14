import Concrete.Native.DevCli

/-- The development CLI: `Concrete.Native.DevCli.run` publishing with `Native.buildInto`, the plain
publication transaction. It has no publication barrier (`Concrete.Native.PublicationControl`). -/
def main (args : List String) : IO UInt32 :=
  Concrete.Native.DevCli.run Concrete.Native.buildInto args
