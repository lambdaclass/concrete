import Concrete.Native.Build
import NativePolicy

/-!
# Runner controls (R-0743 step 7d.2)

Runs in the package build on every release target, with the package's native policy. The fixture
is selected through the CLI's own selection (`Driver.selectBuild`) and built by the real plans
(`llvmPlan`, `lcbPlan`) through the real runner. Each control changes one thing about a real run
and requires `check` to reject the trace with its exact reason, next to the passing baseline:

The checker sees successful executions even in the digest and lowering controls. Those controls
compare a genuine run with a plan from an alternate pin or target. Each checks that the first
rejection is the mismatched evidence itself. The runner separately refuses invalid file identities
before they can execute.

Usage: `runner-controls TARGET POLICY`, in a directory holding `answer.con`.
-/

open System Concrete Concrete.Native Concrete.NativePolicy Concrete.Driver

set_option autoImplicit false

private def ensure (ok : Bool) (message : String) : IO Unit :=
  unless ok do throw (IO.userError message)

/-- A fresh stage holding the plan's roots. -/
private def stageFor (label : String) : IO FilePath := do
  let stage ← freshSibling (FilePath.mk "controls" / label) label
  return stage

private def runSteps (stage : FilePath) (roots : List (FilePath × ByteArray))
    (steps : List Step) (between : Nat → IO Unit := fun _ => pure ()) : IO Trace := do
  for (path, bytes) in roots do writeNew (stage / path) bytes
  let mut records := #[]
  for (s, i) in steps.zipIdx do
    between i
    let record ← s.run stage
    ensure (record.exitCode == 0) s!"control job {i} exited {record.exitCode}: {record.stderr}"
    records := records.push record
  return ⟨records.toList⟩

private def expectReason (label : String) (plan : Plan) (trace : Trace) (expected : Reason) :
    IO Unit := do
  match check plan trace with
  | .error reason =>
    ensure (reason == expected)
      s!"{label}: rejected with {reason.render}, expected {expected.render}"
    IO.println s!"ok   {label}: {reason.render}"
  | .ok () => throw (IO.userError s!"{label}: accepted a trace the control must reject")

private def planOf (selection : Selection) (p : Policy) (stage : FilePath) (backend : String) :
    IO Plan := do
  let plans ← IO.ofExcept ((selectionPlans selection p stage).mapError Refusal.render)
  let some (_, plan) := plans.find? (·.1 == backend) | throw (IO.userError s!"no {backend} plan")
  return plan

private def checkBaseline (label : String) (plan : Plan) (trace : Trace) : IO Unit := do
  match check plan trace with
  | .ok () => IO.println s!"ok   baseline {label}: accepted {trace.records.length} jobs"
  | .error reason => throw (IO.userError s!"baseline {label} rejected: {reason.render}")

private def inPlan (plan : Plan) (index : Nat) (step : Step) : Plan :=
  { plan with steps := plan.steps.set index step }

private def processStep (step : Step) (job : Job) : Step :=
  { step with action := .process job }

private def copyExecutable (source : Identity) (destination : FilePath) : IO Identity := do
  let bytes ← readPinned source
  writeNew destination bytes
  IO.setAccessRights destination { user := { read := true, execution := true } }
  return ⟨destination, ← IO.FS.realPath destination, source.digest⟩

private def checkLinkEvidence (selection : Selection) (p : Policy) (backend : String)
    (plan : Plan) (trace : Trace) : IO Unit := do
  let index := plan.steps.length - 1
  let some linkStep := plan.steps.getLast? | throw (IO.userError "expected a link step")
  let .process link := linkStep.action | throw (IO.userError "expected a process link")
  let identity := link.executable.identity
  let some (pinIndex, pin) :=
      link.orderedInputs.toList.zipIdx.findSome? (fun (input, i) =>
        match input with
        | .pinned file => some (i, file)
        | _ => none)
    | throw (IO.userError "expected a pinned input")
  ensure (identity.digest != pin.digest) "control requires distinct executable and input digests"
  let withDigest := processStep linkStep { link with executable := { link.executable with
    identity := { identity with digest := pin.digest } } }
  expectReason s!"{backend} executable bytes" (inPlan plan index withDigest) trace
    (.executableBytes index)
  match p.platform with
  | .armDarwin _ =>
    let some launcher := link.launcher | throw (IO.userError "expected a Darwin link launcher")
    ensure (launcher.digest != pin.digest) "control requires distinct launcher and input digests"
    let changed := processStep linkStep { link with launcher := some { launcher with digest := pin.digest } }
    expectReason s!"{backend} launcher bytes" (inPlan plan index changed) trace (.launcherBytes index)
  | .x86Linux _ | .armLinux _ =>
    ensure link.launcher.isNone "expected no Linux link launcher"
    IO.println s!"ok   {backend}: Linux link has no launcher for the launcherBytes control"
  let withInvocation := processStep linkStep { link with env := link.env.push ("CONTROL", "1") }
  expectReason s!"{backend} invocation" (inPlan plan index withInvocation) trace
    (.invocation index)

  let inputStage ← stageFor s!"{backend}-pin"
  let path := inputStage / pin.path.fileName.getD "pinned-input"
  let original ← readPinned pin
  writeNew path original
  let copied : Identity := ⟨path, ← IO.FS.realPath path, pin.digest⟩
  let replacePin (plan : Plan) (pin' : Identity) : IO Plan := do
    let some step := plan.steps.getLast? | throw (IO.userError "expected a link step")
    let .process job := step.action | throw (IO.userError "expected a process link")
    let argv := job.argv.map fun arg => if arg == pin.path.toString then path.toString else arg
    let inputs := job.orderedInputs.set! pinIndex (.pinned pin')
    return inPlan plan index (processStep step { job with argv, orderedInputs := inputs })
  let stage ← stageFor s!"{backend}-original-pin"
  let baseline ← replacePin (← planOf selection p stage backend) copied
  checkBaseline s!"{backend} with copied pin" baseline (← run stage baseline)

  -- An ELF object permits trailing padding; a TAPI stub permits a trailing newline.
  let substituted := original.push (if p.target == .armDarwin then 10 else 0)
  let some digest := hexDigest substituted | throw (IO.userError "unhashable substitute")
  ensure (digest != copied.digest) "control requires different pinned input bytes"
  IO.FS.writeBinFile path substituted
  let stage ← stageFor s!"{backend}-substituted-pin"
  let expected ← replacePin (← planOf selection p stage backend) copied
  let actual ← replacePin expected { copied with digest }
  let trace ← run stage actual
  checkBaseline s!"{backend} with substituted pin and its own digest" actual trace
  expectReason s!"{backend} substituted pinned input" expected trace (.substitutedInput index path)

private def sweepFailure (sweep : IO Unit) : IO (Option String) := do
  try
    sweep
    return none
  catch e => return some (toString e)

private def checkFreshPins (p : Policy) : IO Unit := do
  let stage ← stageFor "fresh-pins"
  let firstPath := stage / "first-tool"
  let laterPath := stage / "later-library"
  let first : ByteArray := ⟨Array.replicate (64 * 1024 + 65) 0x9a⟩
  let later := "later library".toUTF8
  writeNew firstPath first
  writeNew laterPath later
  let firstPin ← identify firstPath
  let laterPin ← identify laterPath
  let policy := { p with clang := { p.clang with identity := firstPin },
                         runtimeLibraries := #[laterPin] }
  let some laterIndex := policy.files.findIdx? (fun pin => decide (pin = laterPin))
    | throw (IO.userError "control requires the later pin in the sweep")
  ensure (decide (policy.files[0]? = some firstPin) && laterIndex >= 4)
    "control requires pins at least four indices apart"
  verifyFiles policy
  ensure ((← readPinned firstPin) == first) "pinned read lost bytes at a chunk boundary"
  IO.FS.writeBinFile laterPath (later.set! 0 0x41)
  let laterFailure := some s!"native tool identity mismatch: {laterPath}"
  ensure ((← sweepFailure (verifyFiles policy)) == laterFailure) "sweep missed the later changed pin"
  IO.FS.writeBinFile firstPath (first.set! (64 * 1024) 0x9b)
  let firstFailure := some s!"native tool identity mismatch: {firstPath}"
  let released ← IO.mkRef false
  let synchronized := verifyFilesWith policy fun index recordedFailure => do
    if index == 0 then
      repeat
        if let some failed ← recordedFailure then
          ensure (failed == laterIndex) s!"expected the later pin to fail first, got index {failed}"
          released.set true
          break
        IO.sleep 1
  let failure ← sweepFailure synchronized
  ensure (← released.get) "sweep did not release pin 0 after recording the later failure"
  ensure (failure == firstFailure)
    "sweep failed to report pin 0 after recording the later failure"
  IO.println "ok   the per-build sweep reports pin 0 after recording the later pin's failure"

  -- Put the FIFO within the initial four claims, with no writer to unblock an accidental open.
  IO.FS.removeFile laterPath
  let mkfifo ← IO.Process.output { cmd := "mkfifo", args := #[laterPath.toString] }
  ensure (mkfifo.exitCode == 0) s!"cannot create FIFO control: {mkfifo.stderr}"
  let fifoPolicy := { p with clang := { p.clang with identity := firstPin },
                             linker := { p.linker with identity := laterPin },
                             runtimeLibraries := #[] }
  ensure ((← sweepFailure (verifyFiles fifoPolicy)) == firstFailure)
    "later FIFO hid the first changed pin"
  IO.FS.writeBinFile firstPath first
  ensure ((← sweepFailure (verifyFiles fifoPolicy)) ==
    some s!"read pinned input {laterPath}: not a regular file: {laterPin.resolved}")
    "sweep did not reject the FIFO as a non-regular file"
  IO.println "ok   the sweep rejects a FIFO promptly and preserves earlier failures"

def main (args : List String) : IO Unit := do
  let (targetName, policyPath, freshOnly) ← match args with
    | [targetName, policyPath] => pure (targetName, policyPath, false)
    | [targetName, policyPath, "fresh-pins"] => pure (targetName, policyPath, true)
    | _ => throw (IO.userError "usage: runner-controls TARGET POLICY [fresh-pins]")
  let target ← IO.ofExcept (Target.decode targetName)
  let p ← IO.ofExcept (decode target (← IO.FS.readFile policyPath))
  IO.FS.createDirAll "controls"
  if freshOnly then return ← checkFreshPins p
  verifyFiles p
  let selection ← match ← (selectBuild "answer.con" none (pure target.lcb)).run with
    | .ok selection => pure selection
    | .error refusal => throw (IO.userError refusal.render)
  -- Baselines: both backends' real runs are accepted, and their images behave alike.
  let mut observed := #[]
  for backend in ["llvm", "lcb"] do
    let stage ← stageFor s!"baseline-{backend}"
    let plan ← planOf selection p stage backend
    let trace ← run stage plan
    checkBaseline backend plan trace
    checkLinkEvidence selection p backend plan trace
    if backend == "lcb" then
      let some runtime := plan.steps[1]? | throw (IO.userError "expected runtime lowering")
      let .lowerRuntime actual input output := runtime.action
        | throw (IO.userError "expected runtime lowering")
      let alternate := if actual == Backend.LCB.Target.x86_64Linux then
        Backend.LCB.Target.aarch64Linux else Backend.LCB.Target.x86_64Linux
      let changed := { runtime with action := .lowerRuntime alternate input output }
      expectReason "LCB lowering output" (inPlan plan 1 changed) trace (.lowering 1)
    let image ← IO.Process.output { cmd := (stage / s!"{backend}.exe").toString, inheritEnv := false }
    observed := observed.push (image.exitCode, image.stdout, image.stderr)
  ensure (observed == #[(42, "", ""), (42, "", "")])
    s!"expected both images to exit 42 with empty streams: {repr observed}"
  IO.println "ok   both images exit 42 with empty streams"
  let stage ← stageFor "reordered"
  let plan ← planOf selection p stage "llvm"
  let [s0, s1, s2] := plan.steps | throw (IO.userError "unexpected LLVM plan shape")
  expectReason "reordered jobs" plan (← runSteps stage plan.roots [s1, s0, s2])
    (.jobOrder 0 (.handoff .llvmComponentObject) (.handoff .llvmLauncherObject))
  let separate ← stageFor "substitute-producer"
  let producer ← planOf selection p separate "llvm"
  let some first := producer.steps.head? | throw (IO.userError "expected component compile")
  let .process compile := first.action | throw (IO.userError "expected a compile process")
  let argv := compile.argv.map fun a => if a == "-O0" then "-O1" else a
  let optimized := processStep first { compile with argv }
  discard (runSteps separate producer.roots [optimized])
  let other ← IO.FS.readBinFile (separate / "component.o")

  let stage ← stageFor "substituted"
  let plan ← planOf selection p stage "llvm"
  let substitute (i : Nat) : IO Unit := do
    if i == 2 then
      let original ← IO.FS.readBinFile (stage / "component.o")
      ensure (other != original) "the substitute object has the original's bytes"
      IO.FS.removeFile (stage / "component.o")
      writeNew (stage / "component.o") other
  expectReason "substituted local input" plan (← runSteps stage plan.roots plan.steps substitute)
    (.substitutedInput 2 "component.o")
  let stage ← stageFor "missing"
  let plan ← planOf selection p stage "llvm"
  expectReason "missing job" plan (← runSteps stage plan.roots (plan.steps.take 2))
    (.missingJob 2 (.handoff .linker))
  let stage ← stageFor "executable"
  let plan ← planOf selection p stage "llvm"
  let [s0, s1, s2] := plan.steps | throw (IO.userError "unexpected LLVM plan shape")
  let .process link := s2.action | throw (IO.userError "unexpected link step")
  let executableDir ← stageFor "alternate-linker"
  let binary ← copyExecutable link.executable.identity
    (executableDir / link.executable.identity.path.fileName.getD "linker")
  let executable := { link.executable with identity := binary }
  let alternateLink := processStep s2 { link with executable }
  expectReason "wrong executable identity" plan
    (← runSteps stage plan.roots [s0, s1, alternateLink]) (.executable 2)
  let stage ← stageFor "extra"
  let plan ← planOf selection p stage "llvm"
  let analysis : Step := ⟨.analysis, .process (p.disassemble stage "llvm.exe")⟩
  let trace ← runSteps stage plan.roots (plan.steps ++ [analysis])
  let alternate ← stageFor "alternate-cwd"
  writeNew (alternate / "llvm.exe") (← IO.FS.readBinFile (stage / "llvm.exe"))
  let mismatched : Step := ⟨.analysis, .process (p.disassemble alternate "llvm.exe")⟩
  let matched ← mismatched.run alternate
  ensure (matched.exitCode == 0) s!"working-directory baseline failed: {matched.stderr}"
  let outcome ← try
    discard (mismatched.run stage)
    pure none
  catch e => pure (some (toString e))
  ensure (outcome == some s!"job directory does not match its stage: {stage}")
    s!"cwd mismatch did not trigger the runner's directory refusal: {outcome}"
  expectReason "extra job" plan trace (.extraJob 3 .analysis)
  let some disassembly := trace.records.getLast? | throw (IO.userError "no analysis record")
  let analysisPlan : Plan := { plan with steps := plan.steps ++ [analysis] }
  checkBaseline "analysis with no file output" analysisPlan trace
  let extraOutput := { disassembly with outputs := [disassembly.stdout.toUTF8] }
  expectReason "analysis with an extra file output" analysisPlan
    { records := trace.records.set plan.steps.length extraOutput } (.outputCount plan.steps.length)
  let hasMain := (disassembly.stdout.splitOn "\n").any fun line =>
    let label := line.trimAscii.toString
    if target == .armDarwin then label == "_main:" || label.endsWith " <_main>:"
    else label.endsWith " <main>:"
  ensure (disassembly.exitCode == 0 && hasMain)
    "the pinned disassembly through the runner does not show main"
  IO.println "ok   the stack analyzer's pinned disassembly runs through the runner"
  -- A policy whose linker digest differs is refused before the linker runs.
  let stage ← stageFor "unpinned"
  let altered := { p with linker := { p.linker with identity :=
    { p.linker.identity with digest := String.ofList (List.replicate 64 '0') } } }
  let plan ← planOf selection altered stage "llvm"
  let expected := s!"native tool identity mismatch: {p.linker.identity.path}"
  try
    discard (run stage plan)
    throw (IO.userError "unpinned executable bytes: the runner ran an unpinned linker")
  catch e =>
    ensure (toString e == expected) s!"unpinned executable bytes: {e}"
    let linked ← (stage / "llvm.exe").pathExists
    ensure (!linked) "unpinned executable bytes: the linker ran"
    IO.println s!"ok   unpinned executable bytes: {e}"
