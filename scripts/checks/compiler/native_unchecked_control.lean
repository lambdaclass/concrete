import Concrete.Native.Build

/-! The checked-publication control changes only the route of the selected backend outputs (and
the route the selection names, which the receipts record). -/

open Concrete Concrete.Driver Concrete.NativePolicy Concrete.Backend System

private def requiredEnv (name : String) : IO String := do
  let some value ← IO.getEnv name | throw (IO.userError s!"missing {name}")
  return value

private def buildWithUncheckedOutput (source dir : FilePath) : ExceptT Refusal IO Unit := do
  let readTarget := toolIO "select the native target" do
    IO.ofExcept (Target.decode (← requiredEnv "CONCRETE_NATIVE_TARGET"))
  let checked ← selectBuild source none (Target.lcb <$> readTarget)
  let target ← readTarget
  let unchecked (backend : Interfaces.BackendKind) :=
    (Driver.run (production (productionProfile backend checked.target checked.ssaWork))
      .unchecked checked.input.stageSource).mapError (Driver.Failure.toRefusal backend)
  let llvm ← liftExcept (unchecked .llvm)
  let lcb ← liftExcept (unchecked .lcb)
  let body ← match result : EmitLCB.assemble lcb with
    | .ok asm => pure ⟨asm, result⟩
    | .error e => throw (LCB.assembleRefusal e)
  let policy ← toolIO "load the native tool policy" do
    let path ← requiredEnv "CONCRETE_NATIVE_POLICY"
    discard (IO.ofExcept (storeRoot path))
    let policy ← IO.ofExcept (decode target (← IO.FS.readFile path))
    verifyFiles policy
    return policy
  Native.buildInto policy dir
    { checked with route := .unchecked, llvm := some llvm, lcb := some ⟨lcb, body⟩ }
    (← Native.executableEnvironment)

def main (args : List String) : IO UInt32 := do
  let ["build", source, "-o", dir] := args
    | throw (IO.userError "expected build SOURCE -o OUTPUT")
  match ← (buildWithUncheckedOutput source dir).run with
  | .ok () => return 0
  | .error refusal =>
    IO.eprintln refusal.render
    return refusal.exitCode
