import Lean

/-!
# Population of the independent slice-0 semantics (`trust_ban.sh`)

`ConcreteChecks/IndependentSpec/Audit.lean` audits the constants of every module of
`ConcreteChecks.IndependentSpec` in its import closure. This program checks that the closure is the
whole directory: every Lean source under `ROOT/ConcreteChecks/IndependentSpec`, at any depth, other
than `Audit.lean` itself, names a module (its path below `ROOT`, `/` read as `.`) in the import
closure of the built `ConcreteChecks.IndependentSpec.Audit`. It reads the directory on every run, so
a module added later and imported nowhere fails it even when Lake replays the audit from its cache.

Usage: `lake env lean --run scripts/proofs/indep_population.lean ROOT`. It prints each module of the
directory that is outside the closure, one per line, sorted, and exits 1 if there is one; it exits 2
if it cannot read the directory or import the audit.
-/

open Lean System

/-- The audited directory, below the package root. -/
def auditedDir : List String := ["ConcreteChecks", "IndependentSpec"]

/-- The audit module, whose import closure must hold every other module of the directory. -/
def audit : Name := `ConcreteChecks.IndependentSpec.Audit

/-- The modules of the Lean sources under `dir`, at any depth, named below `pre`. -/
partial def sources (dir : FilePath) (pre : Name) : IO (Array Name) := do
  let mut out := #[]
  for entry in ← dir.readDir do
    if ← entry.path.isDir then
      out := out ++ (← sources entry.path (pre.str entry.fileName))
    else if entry.path.extension == some "lean" then
      if let some stem := entry.path.fileStem then
        out := out.push (pre.str stem)
  return out

def main (args : List String) : IO UInt32 := do
  let [root] := args
    | IO.eprintln "usage: indep_population.lean ROOT"; return 2
  let dir := auditedDir.foldl (· / ·) (root : FilePath)
  let pre := auditedDir.foldl Name.str .anonymous
  let present ← try sources dir pre catch e =>
    IO.eprintln s!"cannot read {dir}: {e}"; return 2
  if !present.contains audit then
    IO.eprintln s!"{dir} has no Audit.lean"; return 2
  initSearchPath (← findSysroot)
  let env ← try importModules #[{ module := audit }] {} catch e =>
    IO.eprintln s!"cannot import {audit}: {e}"; return 2
  let closure := env.header.moduleNames
  let missing := (present.filter fun m => m != audit && !closure.contains m).qsort
    (·.toString < ·.toString)
  for m in missing do IO.println m
  return if missing.isEmpty then 0 else 1
