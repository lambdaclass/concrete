import Lean

/-! Build the generator in a private Lean search path, then judge the registered
compiler against the specification on the generated corpus (`Corpus.lean`).
The shared bounded runner owns the deadline for the entire campaign. -/

open System
set_option autoImplicit false

def main (args : List String) : IO UInt32 := do
  unless args.isEmpty do
    throw (IO.userError "the Slice 0 corpus gate takes no arguments")
  let dir := "scripts/checks/compiler/diff_fuzz"
  IO.FS.withTempDir fun work => do
    let lean := #["env", "lean", "-M", "16000"]
    let build ← IO.Process.spawn {
      cmd := "lake"
      args := lean ++ #[s!"--root={dir}", "-o", (work / "Slice0.olean").toString, s!"{dir}/Slice0.lean"]
    }
    let status ← build.wait
    if status != 0 then return status
    let inherited := (← IO.getEnv "LEAN_PATH").getD ""
    let searchPath := work.toString ++ (if inherited.isEmpty then "" else ":" ++ inherited)
    let corpus ← IO.Process.spawn {
      cmd := "lake"
      args := lean.push s!"{dir}/Corpus.lean"
      env := #[("LEAN_PATH", some searchPath)]
    }
    corpus.wait
