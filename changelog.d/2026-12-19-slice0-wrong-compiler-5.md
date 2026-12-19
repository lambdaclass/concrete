### Wrong-compiler catalogue, round 15 (R-0757)

The catalogue's rerun after #374 exited 2. Its runner now matches the LLVM theorems
([round 15](../docs/slice0/WRONG_COMPILER.md#the-llvm-theorems-round-15)).

- The theorem build adds the modules of theorems that the library root imports and that the old
  target list left out: `Backend.LLVMDetermines`, `Driver.RefusalWork`, `Driver.ManifestRefusals`,
  `Backend.StackBound.Slice0` and `FinalRoots`. `--check` requires every module of `Concrete.lean`
  to be in the theorem build or listed with a reason outside it. V2, V4 and V6, which break
  `LLVMDetermines`, were `INCOMPLETE`; they now read as killed by the theorem build.
- `tests.sh` records a failed build of an emitter's imports or its elaboration as a build, not as a
  failed check without a record. The runner reads a gate whose own build failed as one that ran no row.
- C1's planted survivor moved from the LLVM emitter, which `LLVMDetermines` now covers, to LCB's
  x86-64 assembly printer, which only the premise `P_lcb_compatibility` covers.
- C2 was not wrong: the row it stops at is a build the compiler must accept, refused by the replay
  comparison, as in round 13.
- The `expected` texts of V1 to V6 say what covers them since #374.
