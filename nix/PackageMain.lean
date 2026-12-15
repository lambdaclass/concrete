import PackageCli

/-- The installed CLI: `Concrete.PackageCli.run` publishing with `Native.buildInto`, the plain
publication transaction. It has no publication barrier (`Concrete.Native.PublicationControl`). -/
def main (args : List String) : IO UInt32 :=
  Concrete.PackageCli.run Concrete.Native.buildInto args
