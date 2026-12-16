import Concrete.Native.Build

/-!
# The unchecked route of `concrete build`, for the exhaustive harness

`concrete build` runs only the checked route: checked admission refuses every addition it cannot
prove in range (`AdditionFits`), so no program it builds can trap. The registry also registers
the unchecked route of slice 0 (`Driver.run (production _) .unchecked`: elaboration, eligibility,
typing and `lowerUnchecked`, which keeps a runtime check at every addition), whose images trap.
`build` builds that route's outputs for both backends and publishes them through the
CLI's own native continuation (`Native.buildInto`, the plans, runner, replay and publication
transaction of `concrete build`). It differs from `Main.build` in two places: each backend's
output is the registered unchecked run of the source instead of the checked selection
(`Driver.selectBuild`), and the native target is read before that run rather than after a
target-independent source phase, because `Driver.run` takes the full profile (so a missing
`CONCRETE_NATIVE_TARGET` is reported before a source refusal). The front matter (canonical
project-relative `.con` path, root manifest resolved once, the manifest's SSA work limit, the
native target and tool policy from the Nix shell) is `selectBuild`'s and `Main.build`'s, restated here because `selectBuild` runs the
checked source phase first and so refuses the overflowing programs this route exists for.

The harness runs it as a compiled child process with the arguments, exit statuses and stderr
rendering of `concrete build` (`cli`): the selection resolves the project from the process's
working directory, and `lean --run` would interpret the whole compiler (minutes per program). The
executable is the root of a separate Lake project that requires this workspace, which the
harness's `prepare` subcommand writes under `.lake/` and builds, so its `main` is not a second
`main` of the workspace's targets (the import-fidelity census, ISS-0085, refuses one).

This is the same construction as the checked-publication control
`scripts/checks/compiler/native_unchecked_control.lean`, which takes the unchecked outputs after a
successful checked selection and therefore never reaches an overflowing program.
-/

open System Concrete Concrete.Driver Concrete.NativePolicy Concrete.Backend

namespace Exhaustive.Unchecked

private def requiredEnv (name : String) : IO String := do
  let some value ← IO.getEnv name
    | throw (IO.userError s!"{name} is missing; run concrete in the Nix development shell")
  return value

/-- The selection of `concrete build SOURCE -o DIR` with both backends' outputs taken from the
registered unchecked route, LCB first as in `selectBuild`. `read` receives the
files read, as the CLI's callbacks do, so a later refusal is rendered against them. -/
def select (read : IO.Ref FilesRead) (source : FilePath) :
    ExceptT Refusal IO Selection := do
  let sourcePath ← liftExcept (Stages.Input.parsePath source.toString)
  unless source.extension == some "con" do
    throw (.usageError "expected a project-relative .con path")
  let path ← toolIO "resolve source path" (IO.FS.realPath source)
  let root ← toolIO "resolve project root" (IO.FS.realPath ".")
  unless path == root / source do
    throw (.usageError "source path must be canonical and project-relative")
  let manifestBytes ← liftExcept <| (← Driver.Project.readManifest
    (fun bytes => read.modify ({ · with manifest := some bytes }))
    (root / "Concrete.toml")).mapError Refusal.manifest
  let resolution ← liftExcept ((Driver.Project.resolve manifestBytes).mapError Refusal.manifest)
  let ssaWork := Driver.ssaWorkOf resolution.settings
  let bytes ← toolIO "read source" (IO.FS.readBinFile path)
  let input ← liftExcept (Stages.Input.ofPath sourcePath bytes)
  read.modify ({ · with source := some input.stageSource })
  let target ← toolIO "detect native target" do
    IO.ofExcept (Target.decode (← requiredEnv "CONCRETE_NATIVE_TARGET"))
  let unchecked (backend : Interfaces.BackendKind) :=
    (Driver.run (production (productionProfile backend target.lcb ssaWork)) .unchecked
      input.stageSource).mapError (Driver.Failure.toRefusal backend)
  let lcb ← liftExcept (unchecked .lcb)
  let body ← match result : EmitLCB.assemble lcb with
    | .ok asm => pure ⟨asm, result⟩
    | .error e => throw (LCB.assembleRefusal e)
  let llvm ← liftExcept (unchecked .llvm)
  return ⟨.unchecked, resolution.version, target.lcb, ssaWork,
    Driver.imageStackBytesOf resolution.settings, some llvm, some ⟨lcb, body⟩, input,
    resolution.identity, manifestBytes⟩

/-- `concrete build SOURCE -o DIR` on the unchecked route. -/
def build (read : IO.Ref FilesRead) (source dir : FilePath) :
    ExceptT Refusal IO Unit := do
  let selection ← select read source
  let policy ← toolIO "load the development native tool policy" do
    let path ← requiredEnv "CONCRETE_NATIVE_POLICY"
    discard (IO.ofExcept (storeRoot path))
    let target ← IO.ofExcept (Target.decode (← requiredEnv "CONCRETE_NATIVE_TARGET"))
    let policy ← IO.ofExcept (decode target (← IO.FS.readFile path))
    verifyFiles policy
    return policy
  Native.buildInto policy dir selection (← Native.executableEnvironment)

/-- The process behaviour of `concrete build` (`Main.main`): exit 0, or the refusal's line on
stderr and its exit status. -/
def main (source dir : FilePath) : IO UInt32 := do
  let read ← IO.mkRef {}
  let result ← try (build read source dir).run catch e => pure (.error (.internal (toString e)))
  match result with
  | .ok () => return 0
  | .error refusal =>
    match ← (writeOutput "stderr" IO.getStderr ((refusal.renderIn (← read.get)).push '\n')).run with
    | .ok () => return refusal.exitCode
    | .error outputFailure => return outputFailure.exitCode

/-- The command line of the generated executable (`prepare`): `build SOURCE -o DIR`, as
`concrete build` without `--backend`. -/
def cli (args : List String) : IO UInt32 := do
  match args with
  | ["build", source, "-o", dir] => main source dir
  | _ =>
    IO.eprintln "usage: slice0-exhaustive-unchecked build SOURCE.con -o OUTPUT-DIRECTORY"
    return 2

end Exhaustive.Unchecked
