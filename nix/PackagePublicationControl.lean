import PackageCli
import Concrete.Native.PublicationControl

/-- Publication qualification only (`nix/QualifyPolicy.lean`): the installed CLI's code
(`Concrete.PackageCli.run`) with the stdin barrier between stage validation and rename
(`Native.buildIntoControlled`). The package build installs it in the fixtures output, never as
`concrete`; the installed CLI has no barrier. -/
def main (args : List String) : IO UInt32 :=
  Concrete.PackageCli.run Concrete.Native.buildIntoControlled args
