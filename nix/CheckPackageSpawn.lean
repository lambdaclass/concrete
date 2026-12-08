import Concrete.Native.SpawnBoundary

def main : IO Unit := do
  IO.ofExcept (← Concrete.Native.auditSpawnModule `PackageMain)
  IO.println "ok   package CLI reaches only the authorized spawn boundary"
