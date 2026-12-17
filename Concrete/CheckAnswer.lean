/-!
# The answer channel of a check helper

The gates run each check helper (a Lean program run with `lean --run`, usually through Lake)
through `bounded_tool` (`scripts/checks/lib/bounded.sh`), and the wrong-compiler runner through
`Exec.tool` (`scripts/checks/compiler/wrong_compiler.lean`). Both name a fresh, absent file in the
environment variable `BOUNDED_ANSWER`. Lake and Lean exit 1 for their own failures (a missing
workspace, a missing `.olean`, an uncaught exception), and 1 is also a status helpers answer with,
so the status alone does not say whether the helper's checks ran. A helper's status is read as its
answer only when the helper wrote that same status to the answer file (`bounded_helper_class`,
`answerClass`). `report` writes it.

A check reports an answer only when it ran to a verdict. `check` runs a body in `Check`, whose own
failure (`fail`, or `throw` of a `String`) is the check's verdict: answer 1. So is the compiler's
refusal of a program the check needs it to accept (`accepted`). An exception of `IO`
(a file that cannot be read, a missing variable, any `IO.userError`) is not a verdict: it escapes
`check`, nothing is reported, and Lean's runtime exits 1 without an answer, which the classifiers
read as a tool failure.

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

/-- A check: `IO` whose own failures (`throw` of a `String`) are the check's verdict, apart from
`IO`'s exceptions, which are a tool's. -/
abbrev Check := ExceptT String IO

/-- The check fails, with `why`. -/
def fail {α : Type} (why : String) : Check α := throw why

/-- The check fails with `why` unless `ok`. -/
def require (ok : Bool) (why : String) : Check Unit := unless ok do fail why

/-- What the compiler returned on `program`, which the check needs it to accept. A refusal is the
check's verdict and names the program and the refusal (`render`), unless `tool` holds of it (the
refusal reports an unusable file or tool, not the program): that is an exception of `IO`. -/
def accepted {ε α : Type} (program : String) (render : ε → String) (result : Except ε α)
    (tool : ε → Bool := fun _ => false) : Check α :=
  match result with
  | .ok value => pure value
  | .error refusal =>
    if tool refusal then throwThe IO.Error (IO.userError s!"{program}: {render refusal}")
    else fail s!"the compiler refuses {program}: {render refusal}"

/-- What `action` reads of a file, or `none` when there is no such file, which is the check's verdict
to give. Any other failure (a disk, a permission) says nothing about the file: it stays an exception
of `IO`. -/
def present? {α : Type} (action : IO α) : IO (Option α) := do
  match ← action.toBaseIO with
  | .ok value => return some value
  | .error (.noFileOrDirectory ..) => return none
  | .error failure => throw failure

/-- The `main` of a helper whose checks fail in `Check`: 0 when `body` returns, 1 when it fails
(its reason printed on stderr), each reported (`report`). An exception of `IO` escapes unreported. -/
def check (body : Check Unit) : IO UInt32 := do
  match ← body.run with
  | .ok () => report 0
  | .error why =>
    IO.eprintln s!"check failed: {why}"
    report 1

end Concrete.CheckAnswer
