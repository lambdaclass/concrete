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
    match args with
    | ["help"] | ["--help"] =>
      IO.println "usage: concrete facts | concrete check-native-policy | concrete --version | concrete help\nNative builds are unavailable until the 7d.2 Lean runner lands."
    | ["--version"] => IO.println packageVersion
    | ["facts"] => IO.println ("\n".intercalate Premises.trustedBaseLines)
    | ["check-native-policy"] => verifyFiles (← installedPolicy)
    | ["check-native-policy", "--mirror-file", root, path] =>
      verifyMirrorFile (← installedPolicy) root path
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
