import Lean

/-! Build the generator in a private Lean search path, then judge the registered
compiler against the specification on the generated corpus (`Corpus.lean`).
The shared bounded runner owns the deadline for the entire campaign.

With the argument `imports` it prints, instead, the modules the gate needs built
before it runs: the imports of `Corpus.lean` and `Slice0.lean` as Lean parses their
headers, but `Slice0` itself, which the gate builds, and the toolchain's `Init`,
`Std` and `Lean`. CI builds exactly these before the gate's bound starts.

With the argument `orchestration` it runs, in place of the campaign, the orchestration check
(`orchestrationChecks` in `Corpus.lean`) under its own bound. -/

open System
set_option autoImplicit false

private def dir : String := "scripts/checks/compiler/diff_fuzz"

/-- The workspace modules `Corpus.lean` and `Slice0.lean` import (module header). -/
private def imports : IO (List Lean.Name) := do
  let mut found : List Lean.Name := []
  for file in [s!"{dir}/Corpus.lean", s!"{dir}/Slice0.lean"] do
    let header ← Lean.parseImports' (← IO.FS.readFile file) file
    for i in header.imports do
      unless i.module == `Slice0 || [`Init, `Std, `Lean].contains i.module.getRoot ||
          found.contains i.module do
        found := found ++ [i.module]
  return found

/-- The generator built, then the corpus run in `mode` (`SLICE0_GATE_MODE`: empty for the gate,
`orchestration` for its orchestration check), which counts its shrinking deadline from the moment
this starts (`SLICE0_GATE_STARTED`, monotonic ms). -/
private def gate (mode : String) : IO UInt32 := do
  let started ← IO.monoMsNow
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
      env := #[("LEAN_PATH", some searchPath), ("SLICE0_GATE_STARTED", some (toString started)),
        ("SLICE0_GATE_MODE", some mode)]
    }
    corpus.wait

def main : List String → IO UInt32
  | [] => gate ""
  | ["orchestration"] => gate "orchestration"
  | ["imports"] => do
    IO.println (" ".intercalate ((← imports).map toString))
    return 0
  | _ => throw (IO.userError "usage: Gate.lean [imports | orchestration]")
