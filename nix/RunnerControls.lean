import Concrete.Native.Build

/-!
# Runner controls (R-0743 step 7d.2)

Runs in the package build on every release target, with the package's native policy. The fixture
is selected through the CLI's own selection (`Driver.selectBuild`) and built by the real plans
(`llvmPlan`, `lcbPlan`) through the real runner. Each control changes one thing about a real run
and requires `check` to reject the trace with its exact reason, next to the passing baseline:

* reordered jobs: the launcher compiles before the component;
* a substituted input: the component object is replaced on disk, before the link, by a valid object
  compiled from the same module at another optimization level;
* a missing job: the run stops before the link;
* a wrong executable identity: the link record declares clang's identity instead of the pinned linker's;
* an extra job: the stack analyzer's pinned disassembly runs after the link;
* unpinned executable bytes: a policy whose linker digest differs is refused before the job runs.

Usage: `runner-controls TARGET POLICY [LAUNCHER]`, in a directory holding `answer.con`.
-/

open System Concrete Concrete.Native Concrete.NativePolicy Concrete.Driver

set_option autoImplicit false

private def ensure (ok : Bool) (message : String) : IO Unit :=
  unless ok do throw (IO.userError message)

/-- A fresh stage holding the plan's roots. -/
private def stageFor (label : String) : IO FilePath := do
  let stage ← freshSibling (FilePath.mk "controls" / label) label
  return stage

private def runSteps (host : Host) (stage : FilePath) (roots : List (FilePath × ByteArray))
    (steps : List Step) (between : Nat → IO Unit := fun _ => pure ()) : IO Trace := do
  for (path, bytes) in roots do writeNew (stage / path) bytes
  let mut records := #[]
  for (s, i) in steps.zipIdx do
    between i
    let record ← s.run host stage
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

def main (args : List String) : IO Unit := do
  let (targetName, policyPath, launcher) ← match args with
    | [t, p] => pure (t, p, none)
    | [t, p, l] => pure (t, p, some (FilePath.mk l))
    | _ => throw (IO.userError "usage: runner-controls TARGET POLICY [LAUNCHER]")
  let host : Host := ⟨launcher⟩
  let target ← IO.ofExcept (Target.decode targetName)
  let p ← IO.ofExcept (decode target (← IO.FS.readFile policyPath))
  verifyFiles p
  IO.FS.createDirAll "controls"
  let selection ← match ← (selectBuild "answer.con" none (pure target.lcb)).run with
    | .ok selection => pure selection
    | .error refusal => throw (IO.userError refusal.render)
  -- Baselines: both backends' real runs are accepted, and their images behave alike.
  let mut observed := #[]
  for backend in ["llvm", "lcb"] do
    let stage ← stageFor s!"baseline-{backend}"
    let plan ← planOf selection p stage backend
    let trace ← run host stage plan
    match check plan trace with
    | .ok () => IO.println s!"ok   baseline {backend}: accepted {trace.records.length} jobs"
    | .error reason => throw (IO.userError s!"baseline {backend} rejected: {reason.render}")
    let image ← IO.Process.output { cmd := (stage / s!"{backend}.exe").toString, inheritEnv := false }
    observed := observed.push (image.exitCode, image.stdout, image.stderr)
  ensure (observed == #[(42, "", ""), (42, "", "")])
    s!"expected both images to exit 42 with empty streams: {repr observed}"
  IO.println "ok   both images exit 42 with empty streams"
  let stage ← stageFor "reordered"
  let plan ← planOf selection p stage "llvm"
  let [s0, s1, s2] := plan.steps | throw (IO.userError "unexpected LLVM plan shape")
  expectReason "reordered jobs" plan (← runSteps host stage plan.roots [s1, s0, s2])
    (.jobOrder 0 (.handoff .llvmComponentObject) (.handoff .llvmLauncherObject))
  let stage ← stageFor "substituted"
  let plan ← planOf selection p stage "llvm"
  let [s0, s1, s2] := plan.steps | throw (IO.userError "unexpected LLVM plan shape")
  let substitute (i : Nat) : IO Unit := do
    if i == 2 then
      let original ← IO.FS.readBinFile (stage / "component.o")
      let job := p.compile stage "component.ll" "substitute.o"
      discard (Step.run host stage ⟨.analysis, .process
        { job with argv := job.argv.map fun a => if a == "-O0" then "-O1" else a }⟩)
      let other ← IO.FS.readBinFile (stage / "substitute.o")
      ensure (other != original) "the substitute object has the original's bytes"
      IO.FS.removeFile (stage / "component.o")
      writeNew (stage / "component.o") other
  expectReason "substituted input" plan (← runSteps host stage plan.roots [s0, s1, s2] substitute)
    (.substitutedInput 2 "component.o")
  let stage ← stageFor "missing"
  let plan ← planOf selection p stage "llvm"
  expectReason "missing job" plan (← runSteps host stage plan.roots (plan.steps.take 2))
    (.missingJob 2 (.handoff .linker))
  let stage ← stageFor "executable"
  let plan ← planOf selection p stage "llvm"
  let [s0, s1, s2] := plan.steps | throw (IO.userError "unexpected LLVM plan shape")
  let .process link := s2.action | throw (IO.userError "unexpected link step")
  let trace ← runSteps host stage plan.roots [s0, s1, s2]
  ensure ((check plan trace).isOk) "executable identity control baseline was rejected"
  let [r0, r1, r2] := trace.records | throw (IO.userError "unexpected LLVM trace shape")
  let clangLink : Step := { s2 with action := .process { link with executable := p.clang } }
  -- Mutate the claimed identity in the real record. Running clang with the linker's argv
  -- would also change the exit status and remove the output, confounding this check.
  expectReason "wrong executable identity" plan ⟨[r0, r1, { r2 with step := clangLink }]⟩
    (.executable 2)
  let stage ← stageFor "extra"
  let plan ← planOf selection p stage "llvm"
  let analysis : Step := ⟨.analysis, .process (p.disassemble stage "llvm.exe")⟩
  let trace ← runSteps host stage plan.roots (plan.steps ++ [analysis])
  expectReason "extra job" plan trace (.extraJob 3 .analysis)
  let some disassembly := trace.records.getLast? | throw (IO.userError "no analysis record")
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
    discard (run host stage plan)
    throw (IO.userError "unpinned executable bytes: the runner ran an unpinned linker")
  catch e =>
    ensure (toString e == expected) s!"unpinned executable bytes: {e}"
    let linked ← (stage / "llvm.exe").pathExists
    ensure (!linked) "unpinned executable bytes: the linker ran"
    IO.println s!"ok   unpinned executable bytes: {e}"
