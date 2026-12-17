import ConcreteChecks.Exhaustive.Harness

/-! Entry point of the slice 0 exhaustive differential run (ConcreteChecks/Exhaustive/Harness.lean
documents the subcommands). From the repository root, inside `nix develop`:

```
lake build concrete ConcreteChecks.Exhaustive.Harness
lake env lean --run scripts/checks/compiler/slice0_exhaustive.lean prepare
lake env lean --run scripts/checks/compiler/slice0_exhaustive.lean selftest
lake env lean --run scripts/checks/compiler/slice0_exhaustive.lean inventory --jobs 4
lake env lean --run scripts/checks/compiler/slice0_exhaustive.lean run --shard 0/8 --jobs 6 --log logs
```
-/

def main (args : List String) : IO UInt32 := Exhaustive.Harness.main args
