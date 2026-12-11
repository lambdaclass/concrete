import Lean

open System

private def copy (source target : FilePath) : IO Unit := do
  if let some parent := target.parent then IO.FS.createDirAll parent
  IO.FS.writeBinFile target (← IO.FS.readBinFile source)

private def installExecutable (source target : FilePath) : IO Unit := do
  copy source target
  let rx : IO.AccessRight := { read := true, execution := true }
  IO.setAccessRights target { user := { rx with write := true }, group := rx, other := rx }

private def run (cmd : String) (args : Array String)
    (env : Array (String × Option String) := #[]) (cwd : Option FilePath := none) : IO Unit := do
  let process ← IO.Process.spawn { cmd, args, env, cwd }
  let status ← process.wait
  unless status == 0 do throw (IO.userError s!"{cmd} exited with status {status}")

private def compilerEnv : IO (Array (String × Option String)) := do
  let some cc ← IO.getEnv "NIX_CC" | throw (IO.userError "missing Nix C compiler")
  return #[("LEAN_CC", some (cc ++ "/bin/clang"))]

private def writePlatform (source : FilePath) (launcher : String) : IO Unit := do
  let path := if launcher.isEmpty then "none" else s!"some {repr launcher}"
  IO.FS.writeFile "PolicyPlatform.lean" ((← IO.FS.readFile source) ++
    s!"def Concrete.NativePolicy.cleanEnvironmentLauncher : Option String := {path}\n")

private def checkPackageSpawn (env : Array (String × Option String)) (glibcStatic : String) :
    IO Unit := do
  let args := #["PackageMain"]
  run ".lake/spawn-audit/bin/audit-spawn" (if glibcStatic.isEmpty then args else args.push glibcStatic) env

def main (args : List String) : IO Unit := do
  match args with
  | ["tools", config, platform, launcher, program, out] =>
    copy config "lakefile.toml"
    writePlatform platform launcher
    for file in ← (FilePath.mk "nix").readDir do
      if file.fileName.endsWith ".lean" then copy file.path file.fileName
    run "lake" #["--no-cache", "--fail-fast", "build", program] (← compilerEnv)
    installExecutable (FilePath.mk ".lake/build/bin" / program) (FilePath.mk out / "bin" / program)
  | ["package", config, platform, launcher, version, policy, lcb, overrides, system, out, fixtures, glibcStatic] =>
    copy config "lakefile.toml"
    writePlatform platform launcher
    copy version "PackageVersion.lean"
    copy (FilePath.mk policy / "PolicyAnchor.lean") "PolicyAnchor.lean"
    for module in ["NativePolicy", "PackageCli", "PackageMain", "PackagePublicationControl",
        "EmitPolicyFixtures", "PolicyControls", "PolicyHarness", "RunnerControls"] do
      copy (FilePath.mk "nix" / (module ++ ".lean")) (module ++ ".lean")
    let lcbRoot := FilePath.mk lcb
    for path in ← lcbRoot.walkDir do
      let relative := (path.toString.drop (lcb.length + 1)).toString
      unless ← path.isDir do copy path (FilePath.mk ".lake/packages/lean-compiler-backend" / relative)
    let flags := if system == "aarch64-darwin" then " -no_uuid -adhoc_codesign" else " --build-id=none"
    let ldFlags := (← IO.getEnv "NIX_LDFLAGS").getD "" ++ flags
    let env := (← compilerEnv).push ("NIX_LDFLAGS", some ldFlags)
    run "lake" #["-d", "scripts/checks/compiler/spawn-audit", "--no-cache", "--fail-fast",
      "build", "audit-spawn"] env
    run ".lake/spawn-audit/bin/audit-spawn" (#["build", "packaged-concrete",
      "--packages=" ++ overrides, "emit-policy-fixtures", "policy-controls", "runner-controls",
      "packaged-publication-control"]) env
    checkPackageSpawn env glibcStatic
    copy ".lake/build/bin/packaged-concrete.audit.sha256"
      (FilePath.mk fixtures / "packaged-concrete.audit.sha256")
    installExecutable ".lake/build/bin/packaged-concrete" (FilePath.mk out / "bin/concrete")
    copy (FilePath.mk policy / "tool-policy.json") (FilePath.mk out / "share/concrete/tool-policy.json")
    -- The publication qualification entry point, laid out like the installation so it loads the
    -- same anchored policy; outside `out`, so `concrete` is the only installed CLI.
    let control := FilePath.mk fixtures / "publication-control"
    installExecutable ".lake/build/bin/packaged-publication-control" (control / "bin/concrete-publication-control")
    copy (FilePath.mk policy / "tool-policy.json") (control / "share/concrete/tool-policy.json")
    let root ← IO.currentDir
    for label in ["first", "second"] do
      let work := root / "fixture-work" / label
      IO.FS.createDirAll work
      run (root / ".lake/build/bin/emit-policy-fixtures").toString
        #[system, (root / "tests/slice0/answer.con").toString, (root / "tests/slice0/trap.con").toString,
          (FilePath.mk fixtures / label).toString] #[] (some work)
    -- The runner's controls: real runs of the fixture's plans with the package's policy.
    let runnerWork := root / "runner-work"
    IO.FS.createDirAll runnerWork
    copy (root / "tests/slice0/answer.con") (runnerWork / "answer.con")
    let runner := (root / ".lake/build/bin/runner-controls").toString
    let runnerArgs := #[system, (FilePath.mk policy / "tool-policy.json").toString]
    run "timeout" (#["--kill-after=5s", "30s", runner] ++ runnerArgs.push "fresh-pins")
      #[] (some runnerWork)
    run runner runnerArgs #[] (some runnerWork)
    let controlRoot := FilePath.mk fixtures / "substitution-inputs"
    let controlInstall := root / "substitution-install"
    let controls := (root / ".lake/build/bin/policy-controls").toString
    run controls #["stage", system, (FilePath.mk policy / "tool-policy.json").toString,
      controlRoot.toString, controlInstall.toString]
    writePlatform platform (← IO.FS.readFile "staged-launcher")
    run ".lake/spawn-audit/bin/audit-spawn" #["build", "packaged-concrete", "--packages=" ++ overrides] env
    checkPackageSpawn env glibcStatic
    installExecutable ".lake/build/bin/packaged-concrete" (controlInstall / "bin/concrete")
    run controls #["check", system, controlRoot.toString, controlInstall.toString]
  | _ => throw (IO.userError "invalid package build arguments")
