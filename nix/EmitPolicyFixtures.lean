import Concrete.Stages
import Concrete.Driver.Registry
import LeanCompilerBackend

open Concrete Concrete.Backend System

private def emit (target : LCB.Target) (route : Interfaces.Route) (source output : FilePath) : IO Unit := do
  let bytes ← IO.FS.readBinFile source
  let name := source.fileName.getD "fixture.con"
  let path := "tests/slice0/" ++ name
  let work := Driver.productionSSAWork
  let llvm ← IO.ofExcept ((Driver.loadRun .llvm (Driver.production (Driver.productionProfile .llvm target work))
    route path bytes).mapError Refusal.render)
  let lcb ← IO.ofExcept ((Driver.loadRun .lcb (Driver.production (Driver.productionProfile .lcb target work))
    route path bytes).mapError Refusal.render)
  let body ← IO.ofExcept ((EmitLCB.assemble lcb).mapError fun e => (LCB.assembleRefusal e).render)
  let some runtime := String.fromUTF8? lcb.runtimeInput
    | throw (IO.userError "invalid LCB runtime input")
  let shim ← IO.ofExcept do
    let mod ← LeanCompilerBackend.Parser.parseModule runtime >>= LeanCompilerBackend.SSA.constructModule
    match target with
    | .x86_64Linux => LeanCompilerBackend.AMD64.emitModuleValidated mod false false
    | .aarch64Linux => LeanCompilerBackend.AArch64.emitModuleValidated mod false false
    | .aarch64Macos => LeanCompilerBackend.AArch64.emitModuleValidated mod true false
  IO.FS.createDirAll output
  IO.FS.writeBinFile (output / "component.ll") (llvm.bytesAt .component)
  IO.FS.writeBinFile (output / "launcher.ll") (llvm.bytesAt .launcher)
  IO.FS.writeFile (output / "lcb_body.s") body
  IO.FS.writeBinFile (output / "lcb_rt.ssa") lcb.runtimeInput
  IO.FS.writeFile (output / "lcb_rt.s") shim

def main (args : List String) : IO Unit := do
  let [host, answer, trap, out] := args
    | throw (IO.userError "expected target, answer source, trap source and output")
  let some target := LCB.Target.ofName (if host == "aarch64-darwin" then "aarch64-macos" else host)
    | throw (IO.userError s!"unknown fixture target: {host}")
  emit target .checked answer (FilePath.mk out / "answer")
  emit target .unchecked trap (FilePath.mk out / "trap")
