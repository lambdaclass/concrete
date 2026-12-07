import Lean

/-! Build and run the registered corpus checks in a private Lean search path. -/
namespace Slice0Fuzz.GateRunner

open System
set_option autoImplicit false

@[extern "concrete_fuzz_watch_signals"] private opaque watchSignals : IO Unit
@[extern "concrete_fuzz_cancelled"] private opaque cancelled : IO UInt32
@[extern "concrete_fuzz_signal_group"] private opaque signalGroup (pid : UInt32) (force : Bool) : IO Unit

private structure Output where
  exitCode : UInt32
  stdout : ByteArray
  stderr : ByteArray

private def workerCount : IO String := do
  let count := (← IO.getEnv "LEAN_NUM_THREADS").getD ""
  if count.isEmpty then return "4"
  unless count.toNat?.any (· > 0) && !count.startsWith "0" do
    throw (IO.userError "LEAN_NUM_THREADS must be a positive integer")
  return toString (min 4 (count.toNat?.getD 4))

private structure Runner where
  helper : String
  env : Array (String × Option String)
  graceMs : Nat := 10000
  processCap : Nat := 40000

private def checkCancellation : IO Unit := do
  if (← cancelled) != 0 then
    throw (IO.userError "watchdog cancelled")

private partial def poll (child : IO.Process.Child {}) (deadline : Nat) : IO (Option UInt32) := do
  checkCancellation
  if let some code ← child.tryWait then
    return some code
  if (← IO.monoMsNow) >= deadline then
    return none
  IO.sleep 20
  poll child deadline

private def attempt (runner : Runner) (budgetMs : Nat) (command : Array String) :
    IO (Option Output) := do
  checkCancellation
  IO.FS.withTempDir fun work => do
    let stdout := work / "out"
    let stderr := work / "err"
    let ready := work / "ready"
    -- Files keep descendants holding standard streams open from blocking the watchdog.
    let child ← IO.Process.spawn {
      cmd := runner.helper
      args := #[toString runner.processCap, stdout.toString, stderr.toString, ready.toString] ++ command
      env := runner.env
      setsid := true
    }
    let status ← try
      let status ← poll child ((← IO.monoMsNow) + budgetMs)
      if status.isNone then
        signalGroup child.pid false
        let graceDeadline := (← IO.monoMsNow) + runner.graceMs
        -- Keep the group leader unreaped until the group has received KILL.
        while (← IO.monoMsNow) < graceDeadline do
          checkCancellation
          IO.sleep 20
        signalGroup child.pid true
        let _ ← child.wait
      pure status
    catch error =>
      signalGroup child.pid true
      let _ ← child.wait
      throw error
    match status with
    | none => return none
    | some exitCode =>
      unless ← ready.pathExists do
        let diagnostic ← if ← stderr.pathExists then IO.FS.readFile stderr else pure ""
        throw (IO.userError s!"child setup exited with status {exitCode}: {diagnostic}")
      return some { exitCode, stdout := ← IO.FS.readBinFile stdout, stderr := ← IO.FS.readBinFile stderr }

private def attempts (runner : Runner) (budgetMs : Nat) (command : Array String) :
    IO (Option (Bool × Output)) := do
  if let some output ← attempt runner budgetMs command then
    return some (false, output)
  return (← attempt runner (2 * budgetMs) command).map (true, ·)

private def bounded (runner : Runner) (label : String) (seconds : Nat)
    (command : Array String) : IO UInt32 := do
  let result ← try
    attempts runner (seconds * 1000) command
  catch error =>
    let sig ← cancelled
    if sig != 0 then return 128 + sig
    IO.eprintln s!"INCOMPLETE: {label} watchdog failed: {error}"
    return 124
  let some (retried, output) := result
    | IO.eprintln s!"INCOMPLETE: {label} timed out after {seconds}s and {2 * seconds}s"
      return 124
  if retried then
    IO.eprintln s!"recovered: {label} timed out after {seconds}s and completed on retry"
  (← IO.getStdout).write output.stdout
  (← IO.getStderr).write output.stderr
  return output.exitCode

private def controls (runner : Runner) : IO Unit := do
  let banner ← attempts runner 3000 #[runner.helper, "banner"]
  unless banner.any (fun (retried, output) => !retried && output.exitCode == 124 &&
      output.stderr == "timeout: sending signal TEST\n".toUTF8) do
    throw (IO.userError "watchdog mistook child stderr or exit 124 for a timeout")
  IO.FS.withTempDir fun work => do
    let lock := (work / "grandchild.lock").toString
    let ready := (work / "grandchild.ready").toString
    let result ← attempts { runner with graceMs := 100 } 1000
      #[runner.helper, "grandchild", lock, ready]
    unless result.any (fun (retried, output) => retried && output.exitCode == 0 &&
        output.stderr.size == 0) do
      throw (IO.userError "watchdog retry could not acquire the TERM-ignoring grandchild's lock")
  let forkBaseline ← attempt runner 3000 #[runner.helper, "fork", "unrestricted"]
  let forkCapped ← attempt { runner with processCap := 1 } 3000 #[runner.helper, "fork", "capped"]
  unless forkBaseline.any (·.exitCode == 0) && forkCapped.any (·.exitCode == 0) do
    throw (IO.userError "watchdog process cap did not distinguish the two fork probes")
  let addressSpace ← attempt runner 3000 #[runner.helper, "address-space"]
  unless addressSpace.any (·.exitCode == 0) do
    throw (IO.userError "watchdog address-space cap did not stop the mapping probe")
  IO.println "Slice 0 watchdog controls passed"

def run : IO UInt32 := do
  let some helper ← IO.getEnv "CONCRETE_FUZZ_CHILD"
    | throw (IO.userError "run nix develop .#fuzz --command concrete-slice0-fuzz")
  let workers ← workerCount
  let runner : Runner := { helper, env := #[("LEAN_NUM_THREADS", some workers)] }
  watchSignals
  try
    controls runner
  catch error =>
    let sig ← cancelled
    if sig != 0 then return 128 + sig
    throw error
  let dir := "scripts/checks/compiler/diff_fuzz"
  IO.FS.withTempDir fun work => do
    let lean := #["lake", "env", "lean", "-M", "16000"]
    let status ← bounded runner "Slice 0 generator build" 60
      (lean ++ #[s!"--root={dir}", "-o", (work / "Slice0.olean").toString, s!"{dir}/Slice0.lean"])
    if status != 0 then return status
    let inherited := (← IO.getEnv "LEAN_PATH").getD ""
    let searchPath := work.toString ++ (if inherited.isEmpty then "" else ":" ++ inherited)
    bounded { runner with env := runner.env.push ("LEAN_PATH", some searchPath) }
      "Slice 0 registered corpus" 120 (lean.push s!"{dir}/Corpus.lean")

end Slice0Fuzz.GateRunner

def main : IO UInt32 := Slice0Fuzz.GateRunner.run
