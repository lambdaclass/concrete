import Concrete.Native.Build

/-!
# The publication qualification barrier (qualification entry points only)

Publication qualification needs to act on the build between the stage's validation and its
rename: inject an entry at the destination, or terminate the process with its stage allocated.
`controlled` adds that barrier to a set of publication operations: after the operations' own
`flush` (which writes the receipt) succeeds, it reads one line from stdin and continues only on
`publish`.

Neither CLI imports this module (`Main.lean`, `nix/PackageMain.lean`), so neither has the barrier.
Only the qualification entry points do: `scripts/checks/compiler/publication_control.lean` (the development CLI's
operations, used by `scripts/checks/compiler/tests.sh`) and `nix/PackagePublicationControl.lean`
(the installed CLI's operations, used by `nix/QualifyPolicy.lean`). Both run the same
`buildIntoWith` transaction as their CLI, so the qualified transaction is the published one.
-/

open System

namespace Concrete.Native

open NativePolicy Driver

/-- Wait on stdin for `publish` after `ops.flush` succeeds; any other line refuses the build. -/
def controlled (ops : Publication.Ops BaseIO Refusal) : Publication.Ops BaseIO Refusal :=
  { ops with
    flush := fun stage => do
      match ← ops.flush stage with
      | .error refusal => pure (.error refusal)
      | .ok () => publicationResult <| (do
          let command ← toolIO "read publication control" do
            (← IO.getStdin).getLine
          unless command == "publish\n" do
            throw (.toolFailure "publication control did not release the build")
          : ExceptT Refusal IO Unit).run }

/-- The barrier changes only `flush`: every other operation is the CLI's own. -/
theorem controlled_eq (ops : Publication.Ops BaseIO Refusal) :
    { controlled ops with flush := ops.flush } = ops := rfl

/-- `buildInto` with the qualification barrier: the same transaction over `controlled` operations. -/
def buildIntoControlled (p : Policy) (original : FilePath) (selection : Selection)
    (env : Evidence.Replay.Environment) : ExceptT Refusal IO Unit :=
  buildIntoWith (controlled (publicationIO p selection env)) original

end Concrete.Native
