import Lean

/-! Build and run the registered corpus checks in a private Lean search path. -/
namespace Slice0Fuzz.GateRunner

open System
set_option autoImplicit false

private def workerCount : IO String := do
  let count := (← IO.getEnv "LEAN_NUM_THREADS").getD "4"
  unless count.toNat?.any (· > 0) && !count.startsWith "0" do
    throw (IO.userError "LEAN_NUM_THREADS must be a positive integer")
  return toString (min 4 (count.toNat?.getD 4))

-- Preserve tighter inherited limits. Linux prlimit applies both the soft and
-- hard caps to the command and all of its descendants.
private def linuxLimits : IO (Array String) := do
  if !Platform.isLinux then return #[]
  let limits ← IO.Process.run {
    cmd := "prlimit", args := #["--as", "--nproc", "--noheadings", "--raw", "--output", "RESOURCE,SOFT"]
  }
  let mut args := #[]
  for (resource, flag, cap) in [("AS", "--as", 64 * 1024 ^ 3), ("NPROC", "--nproc", 40000)] do
    let some [_, soft] := (limits.splitOn "\n").map (·.splitOn " ") |>.find? (·.head? == some resource)
      | throw (IO.userError s!"prlimit did not report {resource}")
    if soft == "unlimited" then
      args := args.push s!"{flag}={cap}"
    else
      let some value := soft.toNat? | throw (IO.userError s!"invalid prlimit value for {resource}")
      if value > cap then args := args.push s!"{flag}={cap}"
  return if args.isEmpty then #[] else #["prlimit"] ++ args ++ #["--"]

private def attempt (seconds : Nat) (command : Array String)
    (env : Array (String × Option String)) : IO (Option IO.Process.Output) := do
  let result ← IO.Process.output {
    cmd := "timeout"
    args := #["--verbose", "--kill-after=10s", s!"{seconds}s"] ++ command
    env := env.push ("LC_ALL", some "C")
  }
  -- The watchdog diagnostic distinguishes a timeout from a child's exit code.
  if (result.stderr.splitOn "\n").any (·.startsWith "timeout: sending signal ") then return none
  return some result

private def bounded (label : String) (seconds : Nat) (command : Array String)
    (env : Array (String × Option String)) : IO UInt32 := do
  let result ← attempt seconds command env
  let result ← match result with
    | some output => pure (some output)
    | none =>
      let retry ← attempt (2 * seconds) command env
      if retry.isSome then
        IO.eprintln s!"recovered: {label} timed out after {seconds}s and completed on retry"
      pure retry
  let some output := result
    | IO.eprintln s!"INCOMPLETE: {label} timed out after {seconds}s and {2 * seconds}s"
      return 124
  (← IO.getStdout).putStr output.stdout
  (← IO.getStderr).putStr output.stderr
  return output.exitCode

def run : IO UInt32 := do
  unless (← IO.getEnv "CONCRETE_GATES_SHELL") == some "1" do
    throw (IO.userError "run the Slice 0 fuzz gate inside nix develop")
  let workers ← workerCount
  let limits ← linuxLimits
  let dir := "scripts/checks/compiler/diff_fuzz"
  IO.FS.withTempDir fun work => do
    let env := #[("LEAN_NUM_THREADS", some workers)]
    let lean := limits ++ #["lake", "env", "lean", "-M", "16000"]
    let status ← bounded "Slice 0 generator build" 60
      (lean ++ #[s!"--root={dir}", "-o", (work / "Slice0.olean").toString, s!"{dir}/Slice0.lean"]) env
    if status != 0 then return status
    let inherited := (← IO.getEnv "LEAN_PATH").getD ""
    let searchPath := work.toString ++ (if inherited.isEmpty then "" else ":" ++ inherited)
    bounded "Slice 0 registered corpus" 120 (lean.push s!"{dir}/Corpus.lean")
      (env.push ("LEAN_PATH", some searchPath))

end Slice0Fuzz.GateRunner

def main : IO UInt32 := Slice0Fuzz.GateRunner.run
