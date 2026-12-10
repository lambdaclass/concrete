/-!
# The answer channel of a check helper

The gates run each check helper (a Lean program run with `lean --run`, usually through Lake)
through `bounded_tool` (`scripts/checks/lib/bounded.sh`), and the wrong-compiler runner through
`Exec.tool` (`scripts/checks/compiler/wrong_compiler.lean`). Both name a fresh, absent file in the
environment variable `BOUNDED_ANSWER`. Lake and Lean exit 1 for their own failures (a missing
workspace, a missing `.olean`, an uncaught exception), and 1 is also a status helpers answer with,
so the status alone does not say whether the helper's `main` ran. A helper's status is read as its
answer only when the helper wrote that same status to the answer file (`bounded_helper_class`,
`helperClass`). `report` writes it; `run` and `check` wrap a helper whose checks fail by throwing.

No part of the compiler uses this module: the `concrete` executable never imports it.
-/

namespace Concrete.CheckAnswer

/-- Write `code` and a newline to the file `BOUNDED_ANSWER` names (nothing when the variable is
unset or empty) and return `code`. A failed write throws, so the helper then exits without an
answer. -/
def report (code : UInt32) : IO UInt32 := do
  if let some path ← IO.getEnv "BOUNDED_ANSWER" then
    unless path.isEmpty do IO.FS.writeFile path s!"{code}\n"
  return code

/-- The `main` of a helper that answers by its status and fails a check by throwing: `body`'s
status, or 1 (a failed check, the status Lean's runtime gives an uncaught exception) when an
exception escapes `body`, printed on stderr as the runtime prints it. The status is reported
(`report`). -/
def run (body : IO UInt32) : IO UInt32 := do
  let code ← try body catch e =>
    IO.eprintln s!"uncaught exception: {e}"
    pure 1
  report code

/-- The `main` of a helper whose checks fail by throwing: 0 when `body` returns, else as `run`. -/
def check (body : IO Unit) : IO UInt32 :=
  run (body *> pure 0)

end Concrete.CheckAnswer
