import Lean

/-! Build and run the registered corpus checks in a private Lean search path. -/
namespace Slice0Fuzz.GateRunner

open System
set_option autoImplicit false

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
  bash : String
  kill : String
  cancel : FilePath
  env : Array (String × Option String)
  graceMs : Nat := 10000
  processCap : Nat := 40000
  addressKiB : Nat := 64 * 1024 * 1024

private def cancelled (runner : Runner) : IO UInt32 := do
  if ← runner.cancel.pathExists then
    return ((← IO.FS.readFile runner.cancel).trimAscii.toString.toNat?.getD 0).toUInt32
  return 0

private def checkCancellation (runner : Runner) : IO Unit := do
  if (← cancelled runner) != 0 then
    throw (IO.userError "watchdog cancelled")

private partial def poll (runner : Runner) (child : IO.Process.Child {}) (deadline : Nat) : IO (Option UInt32) := do
  checkCancellation runner
  if let some code ← child.tryWait then
    return some code
  if (← IO.monoMsNow) >= deadline then
    return none
  IO.sleep 20
  poll runner child deadline

-- Bash supports these limits on Linux and Darwin. Lower the soft limit
-- first so lowering the hard limit never requires increasing either limit.
private def launcher : String := r#"
exec >"$1" 2>"$2" || exit 125
ready=$3
process_cap=$4
address_cap=$5
shift 5
lower_limit() {
  local flag=$1 cap=$2
  local soft hard
  soft=${ ulimit -S "$flag"; } && hard=${ ulimit -H "$flag"; } || return
  if [[ $soft == unlimited || $soft -ge $cap ]]; then
    ulimit -S "$flag" "$cap" || return
  fi
  if [[ $hard == unlimited || $hard -ge $cap ]]; then
    ulimit -H "$flag" "$cap" || return
  fi
}
lower_limit -v "$address_cap" && lower_limit -u "$process_cap" || exit 125
: > "$ready" || exit 125
exec "$@"
"#

private def signal (runner : Runner) (name target : String) : IO Bool := do
  let result ← IO.Process.output { cmd := runner.kill, args := #[s!"-{name}", "--", target] }
  if result.exitCode > 1 then
    throw (IO.userError s!"kill {name} {target} exited with status {result.exitCode}: {result.stderr}")
  return result.exitCode == 0

private def killGroup (runner : Runner) (pid : UInt32) : IO Unit := do
  let leader := toString pid
  let group := "-" ++ leader
  unless ← signal runner "KILL" group do
    -- Cancellation can precede setsid. Kill the unreaped leader directly,
    -- then cover a concurrent setsid before allowing wait to reap it.
    let _ ← signal runner "KILL" leader
    let _ ← signal runner "KILL" group

private def attempt (runner : Runner) (budgetMs : Nat) (command : Array String) :
    IO (Option Output) := do
  checkCancellation runner
  IO.FS.withTempDir fun work => do
    let stdout := work / "out"
    let stderr := work / "err"
    let ready := work / "ready"
    -- Files keep descendants holding standard streams open from blocking the watchdog.
    let child ← IO.Process.spawn {
      cmd := runner.bash
      args := #["-c", launcher, "fuzz-launch", stdout.toString, stderr.toString, ready.toString,
        toString runner.processCap, toString runner.addressKiB] ++ command
      env := runner.env
      setsid := true
    }
    let status ← try
      let status ← poll runner child ((← IO.monoMsNow) + budgetMs)
      if status.isNone then
        let _ ← signal runner "TERM" s!"-{child.pid}"
        let graceDeadline := (← IO.monoMsNow) + runner.graceMs
        -- Keep the group leader unreaped until the group has received KILL.
        while (← IO.monoMsNow) < graceDeadline do
          checkCancellation runner
          IO.sleep 20
        killGroup runner child.pid
        let _ ← child.wait
      pure status
    catch error =>
      killGroup runner child.pid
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
    let sig ← cancelled runner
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

private def bashCommand (runner : Runner) (script : String) : Array String :=
  #[runner.bash, "-c", script, "fuzz-control"]

private def grandchildProbe : String := r#"
if [[ -e $2 ]]; then
  exec 9>>"$1"
  exec "$CONCRETE_FUZZ_FLOCK" 9
fi
printf 'control waiting for grandchild' >&2
(
  exec 9>>"$1" || exit 1
  "$CONCRETE_FUZZ_FLOCK" -n 9 || exit 1
  trap "" TERM
  : > "$2" || exit 1
  exec "$CONCRETE_FUZZ_SLEEP" 30
) &
wait "$!"
"#

private def forkProbe : String := r#"
ulimit -Su && ulimit -Hu || exit 1
children=()
for ((i = 0; i < 8; i++)); do
  "$CONCRETE_FUZZ_SLEEP" 1 &
  children+=("$!")
done
for child in "${children[@]}"; do
  wait "$child" || exit 1
done
"#

-- Darwin refuses to set RLIMIT_AS below the current VM map, which can
-- include large shared mappings. Find an acceptable cap with enough room
-- to exec Bash, but less than the allocation the probe will request.
private def addressProbeCap : String := r#"
low=0
high=${ ulimit -Hv; } || exit 1
while (( low < high )); do
  mid=$(( (low + high) / 2 ))
  if ulimit -Sv "$mid" 2>/dev/null; then
    high=$mid
  else
    low=$((mid + 1))
  fi
done
printf '%s' "$((low + 32768))"
"#

private def describe (result : Option Output) : String :=
  match result with
  | none => "timed out"
  | some output =>
    s!"exit {output.exitCode}, stdout {repr (String.fromUTF8! output.stdout)}, stderr {repr (String.fromUTF8! output.stderr)}"

private def controls (runner : Runner) : IO Unit := do
  let banner ← attempts runner 3000
    (bashCommand runner "printf 'timeout: sending signal TEST\n' >&2; exit 124")
  unless banner.any (fun (retried, output) => !retried && output.exitCode == 124 &&
      output.stderr == "timeout: sending signal TEST\n".toUTF8) do
    throw (IO.userError "watchdog mistook child stderr or exit 124 for a timeout")
  IO.FS.withTempDir fun work => do
    let lock := (work / "grandchild.lock").toString
    let ready := (work / "grandchild.ready").toString
    let result ← attempts { runner with graceMs := 100 } 1000
      ((bashCommand runner grandchildProbe) ++ #[lock, ready])
    unless result.any (fun (retried, output) => retried && output.exitCode == 0 &&
        output.stderr.size == 0) do
      throw (IO.userError "watchdog retry could not acquire the TERM-ignoring grandchild's lock")
  let forkBaseline ← attempt runner 25000 (bashCommand runner forkProbe)
  let forkCapped ← attempt { runner with processCap := 1 } 25000 (bashCommand runner forkProbe)
  -- Bash takes its fork-failure exit after retrying EAGAIN.
  unless forkBaseline.any (·.exitCode == 0) && forkCapped.any (fun output =>
      output.exitCode == 254 && output.stdout == "1\n1\n".toUTF8) do
    throw (IO.userError s!"watchdog fork probes: baseline {describe forkBaseline}, capped {describe forkCapped}")
  let calibration ← attempt runner 3000 (bashCommand runner addressProbeCap)
  let some addressCap := calibration.bind fun output =>
      if output.exitCode == 0 then (String.fromUTF8! output.stdout).toNat? else none
    | throw (IO.userError s!"watchdog address-space calibration: {describe calibration}")
  let allocation := bashCommand runner
    "ulimit -Sv && ulimit -Hv || exit 1; printf -v buffer '%*s' 67108864 ''; exit 0"
  let addressBaseline ← attempt runner 3000 allocation
  let addressCapped ← attempt { runner with addressKiB := addressCap } 3000 allocation
  unless addressBaseline.any (·.exitCode == 0) && addressCapped.any (fun output =>
      output.exitCode == 2 && output.stdout == s!"{addressCap}\n{addressCap}\n".toUTF8) do
    throw (IO.userError s!"watchdog allocation probes: baseline {describe addressBaseline}, capped {describe addressCapped}")
  IO.FS.withTempDir fun work => do
    let command := bashCommand runner (r#"
check_limit() {
  local flag=$1 target=$2 actual
  actual=${ ulimit "$flag"; } || return
  if [[ $actual == unlimited || $actual -gt $target ]]; then
    ulimit "$flag" "$target" || return
    actual=$target
  fi
  printf '%s\n' "$actual"
}
check_limit -Sv 65011712 && check_limit -Hv 66060288 &&
  check_limit -Su 64 && check_limit -Hu 128 || exit 1
exec "$@"
"#)
    let check := bashCommand runner "ulimit -Sv && ulimit -Hv && ulimit -Su && ulimit -Hu"
    let result ← attempt runner 3000
      (command ++ bashCommand runner launcher ++ #[(work / "out").toString, (work / "err").toString,
        (work / "ready").toString, toString runner.processCap, toString runner.addressKiB] ++ check)
    let observed ← if ← (work / "out").pathExists then IO.FS.readBinFile (work / "out") else pure ByteArray.empty
    unless result.any (fun output => output.exitCode == 0 && output.stdout.size > 0 &&
        output.stdout == observed) do
      throw (IO.userError "watchdog launcher changed tighter inherited limits")
  IO.println "Slice 0 watchdog controls passed"

private def tool (name : String) : IO String := do
  let some path ← IO.getEnv ("CONCRETE_FUZZ_" ++ name)
    | throw (IO.userError "run nix develop .#fuzz --command concrete-slice0-fuzz")
  return path

def run (args : List String) : IO UInt32 := do
  unless args.isEmpty || args == ["--controls-only"] do
    throw (IO.userError "usage: concrete-slice0-fuzz [--controls-only]")
  let workers ← workerCount
  let runner : Runner := {
    bash := ← tool "BASH"
    kill := ← tool "KILL"
    cancel := ← tool "CANCEL"
    env := #[("LEAN_NUM_THREADS", some workers), ("BASH_ENV", none)]
  }
  try
    controls runner
    checkCancellation runner
  catch error =>
    let sig ← cancelled runner
    if sig != 0 then return 128 + sig
    throw error
  if args == ["--controls-only"] then return 0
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

def main : List String → IO UInt32 := Slice0Fuzz.GateRunner.run
