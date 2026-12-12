import Concrete.Native.DevCli
import Concrete.Native.PublicationControl

/-- Publication qualification only (`scripts/checks/compiler/tests.sh`): the development CLI
(`Concrete.Native.DevCli.run`) with the stdin barrier between stage validation and rename
(`Native.buildIntoControlled`). It is no target of `lakefile.toml`, whose roots
may not define a second `main` (`import_fidelity.sh`): `tests.sh` builds it as
`concrete-publication-control` from a copy of `lakefile.toml` that adds only this executable. It is
never installed. `concrete build` has no barrier. -/
def main (args : List String) : IO UInt32 :=
  Concrete.Native.DevCli.run Concrete.Native.buildIntoControlled args
