import Concrete.Premises
import NativePolicy
import PolicyAnchor
import PackageVersion

open Concrete System NativePolicy

private def installedPolicy : IO Policy := do
  let exe ← IO.appPath >>= IO.FS.realPath
  let some root := exe.parent >>= (·.parent)
    | throw (IO.userError "cannot locate the Concrete installation")
  let target ← IO.ofExcept (Target.decode nativePolicyTarget)
  load target nativePolicyDigest (root / "share/concrete/tool-policy.json")

def main (args : List String) : IO UInt32 := do
  try
    if nativePolicyTarget == "aarch64-darwin" then
      for name in ["LD_PRELOAD", "DYLD_INSERT_LIBRARIES", "DYLD_LIBRARY_PATH",
          "DYLD_FALLBACK_LIBRARY_PATH", "DYLD_FRAMEWORK_PATH", "DYLD_FALLBACK_FRAMEWORK_PATH",
          "DYLD_VERSIONED_LIBRARY_PATH", "DYLD_VERSIONED_FRAMEWORK_PATH", "DYLD_IMAGE_SUFFIX",
          "DYLD_ROOT_PATH", "DYLD_FORCE_FLAT_NAMESPACE", "DYLD_SHARED_REGION"] do
        if (← IO.getEnv name).isSome then
          throw (IO.userError s!"loader override is present: {name}")
    match args with
    | ["help"] | ["--help"] =>
      IO.println "usage: concrete facts | concrete check-native-policy | concrete --version | concrete help\nNative builds are unavailable until the 7d.2 Lean runner lands."
    | ["--version"] => IO.println packageVersion
    | ["facts"] => IO.println ("\n".intercalate Premises.trustedBaseLines)
    | ["check-native-policy"] => verifyFiles (← installedPolicy)
    | "build" :: _ =>
      IO.eprintln "Concrete native build is unavailable until the 7d.2 Lean runner lands."
      return 1
    | _ =>
      IO.eprintln "unknown command; run concrete help"
      return 1
    return 0
  catch e =>
    IO.eprintln e
    return 1
