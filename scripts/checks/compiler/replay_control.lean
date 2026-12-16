import Concrete.Native.Build
import Concrete.CheckAnswer

/-!
# Controls of the replay comparison and the retained-file check (ROADMAP R-0757)

`concrete build` runs its native plans twice and publishes only when both runs wrote the same bytes
at every output, and only when every file it publishes still holds the bytes its trace recorded
(`Native.buildSelection`). On the pinned tools neither check ever fires, so a compiler without them
builds the same files, and no other check notices (mutants P4, P5 and P6 of
`scripts/checks/compiler/wrong_compiler.lean`).

`replay_control.lean WORK SOURCE` selects the build of `SOURCE` as `concrete build` does
(`Driver.selectBuild`) and runs `buildSelection` itself, with the pinned policy and the real tools,
in fresh directories under the absent directory `WORK`. The only thing a control changes is what one
tool leaves on disk: after a link job ends, one zero byte is appended to one file of its stage
(`disturbed`). The links of one backend run twice, in the build and then in its replay:

- nothing is appended: the build is accepted (the other cases fail for the appended byte alone);
- a linker that does not reproduce its output: the byte goes to the image the link wrote, in the
  replay only. The replay comparison must refuse, for each backend;
- a linker that overwrites an earlier job's output: the byte goes to the first object the link read,
  already recorded. In the replay only, the replay's retained-file check must refuse; in the build
  only, the build's own must.

Each refusal is required whole, so another check that refuses the same run does not count.
`scripts/checks/compiler/tests.sh rows` compiles this file in its own workspace
(`replay_control.toml`, as `native_image_census.toml`).
-/

open System Concrete Concrete.Driver Concrete.NativePolicy Concrete.Native

/-- Which of a backend's two links the control disturbs. -/
inductive When where
  | build | replay
  deriving BEq

/-- The runner's process effects, except that after the link that writes `image`, in the run `when`
names, one zero byte is appended to `file` in the link's stage. `links` counts that image's links. -/
def disturbed (p : Policy) (image file : FilePath) (when_ : When) (links : IO.Ref Nat) :
    RunnerOps IO p :=
  { runnerIO p with
    start := fun job => do
      let result ← (runnerIO p).start job
      if job.val.outputs.contains image then
        let before ← links.modifyGet fun n => (n, n + 1)
        if before == (if when_ == .build then 0 else 1) then
          let path := job.val.cwd / file
          IO.FS.writeBinFile path ((← IO.FS.readBinFile path).push 0)
      return result }

/-- What a run of `buildSelection` ended with: `accepted`, or its refusal as the CLI renders it. -/
def outcome (p : Policy) (stage : FilePath) (selection : Selection) (ops : RunnerOps IO p) : IO String := do
  IO.FS.createDirAll stage
  match ← (buildSelection p stage selection ops).run with
  | .ok _ => return "accepted"
  | .error refusal => return refusal.render

def retained (file : String) : String :=
  (Refusal.toolFailure s!"verify retained build files: retained build file changed during native build: {file}").render

def unreproduced (backend : String) : String :=
  (Refusal.toolFailure s!"{backend} native build differs from its pinned replay").render

/-- The controls: name, image whose link is disturbed, file that gets the byte, run, expected refusal. -/
def controls : List (String × FilePath × FilePath × When × String) := [
  ("an LLVM linker that does not reproduce its output", "llvm.exe", "llvm.exe", .replay, unreproduced "llvm"),
  ("an LCB linker that does not reproduce its output", "lcb.exe", "lcb.exe", .replay, unreproduced "lcb"),
  ("a linker that overwrites an object, in the replay", "llvm.exe", "component.o", .replay, retained "component.o"),
  ("a linker that overwrites an object, in the build", "llvm.exe", "component.o", .build, retained "component.o")]

/-- The arguments and the target and policy the environment names are not under check: a missing or
unusable one is a tool's failure, never the check's verdict. The compiler's refusal of the source is
the verdict (`CheckAnswer.accepted`). -/
def main (args : List String) : IO UInt32 := do
  let [work, source] := args | throw (IO.userError "expected an absent work directory and the source")
  let work := FilePath.mk work
  if ← work.pathExists then throw (IO.userError s!"{work} exists")
  let some targetName ← IO.getEnv "CONCRETE_NATIVE_TARGET"
    | throw (IO.userError "missing CONCRETE_NATIVE_TARGET")
  let some policyPath ← IO.getEnv "CONCRETE_NATIVE_POLICY"
    | throw (IO.userError "missing CONCRETE_NATIVE_POLICY")
  let target ← IO.ofExcept (Target.decode targetName)
  let p ← loadFromStore target policyPath
  CheckAnswer.check do
    let selected ← (selectBuild source none (pure target.lcb) (fun _ => pure ()) (fun _ => pure ())).run
    let selection ← CheckAnswer.accepted source Refusal.render selected
      (tool := (·.code == "TOOL-FAILURE"))
    let plain ← outcome p (work / "plain") selection (runnerIO p)
    CheckAnswer.require (plain == "accepted") s!"the undisturbed build: {plain}"
    for ((name, image, file, when_, expected), i) in controls.zipIdx do
      let got ← outcome p (work / s!"control-{i}") selection (disturbed p image file when_ (← IO.mkRef 0))
      CheckAnswer.require (got == expected) s!"{name}: {got}, not `{expected}`"
      IO.println s!"ok   {name}: {expected}"
