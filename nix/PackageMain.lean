import Concrete.Native.Build
import NativePolicy
import PolicyAnchor
import PackageVersion

open Concrete System NativePolicy

private def usage : String :=
  "usage: concrete build SOURCE.con -o OUTPUT-DIRECTORY [--backend llvm|lcb] | concrete facts | " ++
    "concrete check-native-policy | concrete --version | concrete help"

private def installedPolicy : IO Policy := do
  let exe ← IO.appPath >>= IO.FS.realPath
  let some root := exe.parent >>= (·.parent)
    | throw (IO.userError "cannot locate the Concrete installation")
  let target ← IO.ofExcept (Target.decode nativePolicyTarget)
  load target nativePolicyDigest (root / "share/concrete/tool-policy.json")

/-- `concrete build`: the shared selection, then the typed plans through the runner with the
anchored policy, verified before any native job starts. The source phase runs before the policy
is loaded, so a source refusal wins over installation failures. -/
private def build (source dir : FilePath) (backend : Option Interfaces.BackendKind) :
    ExceptT Refusal IO Unit := do
  let target ← liftExcept ((Target.decode nativePolicyTarget).mapError Refusal.internal)
  let selection ← Driver.selectBuild source backend (pure target.lcb)
  let policy ← Driver.toolIO "load the native tool policy" installedPolicy
  Driver.toolIO "verify the native tool policy" (verifyFiles policy)
  Native.buildInto host policy dir selection

def main (args : List String) : IO UInt32 := do
  try
    if nativePolicyTarget == "aarch64-darwin" then
      for name in ["LD_PRELOAD", "DYLD_INSERT_LIBRARIES", "DYLD_LIBRARY_PATH",
          "DYLD_FALLBACK_LIBRARY_PATH", "DYLD_FRAMEWORK_PATH", "DYLD_FALLBACK_FRAMEWORK_PATH",
          "DYLD_VERSIONED_LIBRARY_PATH", "DYLD_VERSIONED_FRAMEWORK_PATH", "DYLD_IMAGE_SUFFIX",
          "DYLD_ROOT_PATH", "DYLD_FORCE_FLAT_NAMESPACE", "DYLD_SHARED_REGION"] do
        if (← IO.getEnv name).isSome then
          throw (IO.userError s!"loader override is present: {name}")
    let built (backend : Option Interfaces.BackendKind) (source dir : String) : IO UInt32 := do
      match ← (build source dir backend).run with
      | .ok () => return 0
      | .error refusal =>
        IO.eprintln refusal.render
        return refusal.exitCode
    match args with
    | ["help"] | ["--help"] => IO.println usage
    | ["--version"] => IO.println packageVersion
    | ["facts"] => IO.println ("\n".intercalate Premises.trustedBaseLines)
    | ["check-native-policy"] => verifyFiles (← installedPolicy)
    | ["build", source, "-o", dir] => return ← built none source dir
    | ["build", source, "-o", dir, "--backend", "llvm"] => return ← built (some .llvm) source dir
    | ["build", source, "-o", dir, "--backend", "lcb"] => return ← built (some .lcb) source dir
    | _ =>
      IO.eprintln usage
      return 2
    return 0
  catch e =>
    IO.eprintln e
    return 1
