import Concrete.Stages
import Concrete.Driver.Registry
import Concrete.Native.Plan

open Concrete Concrete.Backend System

private def emit (target : LCB.Target) (route : Interfaces.Route) (source output : FilePath) : IO Unit := do
  let bytes ← IO.FS.readBinFile source
  let name := source.fileName.getD "fixture.con"
  let path := "tests/slice0/" ++ name
  let profile := fun backend =>
    Driver.productionProfile backend target Driver.productionSSAWork Driver.productionImageStackBytes
  let llvm ← IO.ofExcept ((Driver.loadRun .llvm (Driver.production (profile .llvm))
    route path bytes).mapError Refusal.render)
  let lcb ← IO.ofExcept ((Driver.loadRun .lcb (Driver.production (profile .lcb))
    route path bytes).mapError Refusal.render)
  let body ← IO.ofExcept ((EmitLCB.assemble lcb).mapError fun e => (LCB.assembleRefusal e).render)
  let shim ← IO.ofExcept (Native.lowerRuntime target lcb.runtimeInput)
  IO.FS.createDirAll output
  IO.FS.writeBinFile (output / "component.ll") (llvm.bytesAt .component)
  IO.FS.writeBinFile (output / "launcher.ll") (llvm.bytesAt .launcher)
  IO.FS.writeFile (output / "lcb_body.s") body
  IO.FS.writeBinFile (output / "lcb_rt.ssa") lcb.runtimeInput
  IO.FS.writeBinFile (output / "lcb_rt.s") shim

def main (args : List String) : IO Unit := do
  let [host, answer, trap, out] := args
    | throw (IO.userError "expected target, answer source, trap source and output")
  let some target := LCB.Target.ofName (if host == "aarch64-darwin" then "aarch64-macos" else host)
    | throw (IO.userError s!"unknown fixture target: {host}")
  emit target .checked answer (FilePath.mk out / "answer")
  emit target .unchecked trap (FilePath.mk out / "trap")
