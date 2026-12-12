import NativePolicy

open Lean System Concrete.NativePolicy

/-!
`render-entry SYSTEM CLANG OUTPUT`: the freestanding platform's entry object (R-0754, round 6).
Writes `OUTPUT/lib/entry.s`, the text `Concrete.NativeEntry.render` gives for the system's stubs,
and assembles it to `OUTPUT/lib/entry.o` with `CLANG` and the exact flags, environment and
stage-relative names of the policy's assembler job (`Policy.assemble`, `Target.codeFlags`). The
policy pins the object (`Freestanding.entry`); the Nix package check re-assembles the same text with
the policy's own job and requires these bytes (`nix/QualifyPolicy.lean`).
-/

private def render (system clang output : String) : IO Unit := do
  let target ← IO.ofExcept (Target.decode system)
  unless target == .armLinux do
    throw (IO.userError s!"no freestanding entry object for {target.name}")
  let lib := FilePath.mk output / "lib"
  IO.FS.createDirAll lib
  IO.FS.writeFile (lib / Concrete.NativeEntry.sourceName)
    (Concrete.NativeEntry.render Concrete.NativeEntry.aarch64Linux)
  let args := target.codeFlags "assembler" ++
    #[Concrete.NativeEntry.sourceName, "-o", Concrete.NativeEntry.objectName]
  let cmd := FilePath.mk clang
  discard (checkedOutput (commandContext cmd args (some lib))
    (← IO.Process.output (dispatchArgs cmd none args (some lib) (environment.push ("TMPDIR", ".")))))

def main (args : List String) : IO Unit := do
  let [system, clang, output] := args
    | throw (IO.userError "usage: render-entry SYSTEM CLANG OUTPUT")
  withContext s!"render the {system} entry object into {output} with {clang}" (render system clang output)
