import Lean.Compiler.CSimpAttr
import Lean.LoadDynlib
import Lake.Util.Proc

namespace SpawnBoundaryControls

def rawSpawn : IO Unit := discard <| IO.Process.spawn { cmd := "spawn-boundary-control" }

mutual
  partial def partialEntry (remaining : Nat) : IO Unit :=
    if remaining == 0 then pure () else partialWorker (remaining - 1)
  partial def partialWorker (remaining : Nat) : IO Unit :=
    if remaining == 0 then rawSpawn else partialEntry remaining
end

@[implemented_by partialEntry]
def implementedEntry (_ : Nat) : IO Unit := pure ()

def replaced (_ : Nat) : IO Unit := pure ()

@[csimp]
theorem replaced_eq : replaced = implementedEntry := rfl

-- The source body of this root mentions only the csimp source. The compiled edge enters
-- implementedEntry and then the mutual partial implementation.
def csimpEntry : IO Unit := replaced 1

def onlyLocallyReplaced (_ : Nat) : IO Unit := pure ()

section
@[local csimp]
theorem onlyLocallyReplaced_eq : onlyLocallyReplaced = implementedEntry := rfl

def localCSimpEntry : IO Unit := onlyLocallyReplaced 1
end

def dynamicLoad : IO Unit := discard <| Lean.Dynlib.load "spawn-boundary-control.so"

-- Bind a harmless symbol under a different declaration name. A symbol match alone
-- must not turn this into a permitted primitive.
@[extern "lean_io_process_get_pid"]
opaque unlisted : BaseIO UInt32

def lakeSpawn := Lake.rawProc { cmd := "spawn-boundary-control" }

def sysrootSpawn : IO System.FilePath := Lean.findSysroot

end SpawnBoundaryControls
