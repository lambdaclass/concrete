import Concrete.Native.DevCli
import Concrete.Native.PublicationControl

/-- Publication qualification only (`scripts/checks/compiler/tests.sh`): the development CLI
(`Concrete.Native.DevCli.run`) with the stdin barrier between stage validation and rename
(`Native.buildIntoControlled`). It is built as `concrete-publication-control` and never installed;
`concrete build` has no barrier. -/
def main (args : List String) : IO UInt32 :=
  Concrete.Native.DevCli.run Concrete.Native.buildIntoControlled args
