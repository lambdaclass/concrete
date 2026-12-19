### Wrong-compiler catalogue, rounds 15 and 16 (R-0757)

The catalogue's rerun after #374 exited 2. Its runner now matches the LLVM theorems
([round 15](../docs/slice0/WRONG_COMPILER.md#the-llvm-theorems-round-15),
[round 16](../docs/slice0/WRONG_COMPILER.md#c1-on-every-host-and-what-llvmdetermines-states-round-16)).

- The theorem build adds the modules of theorems that the library root imports and that the old
  target list left out: `Backend.LLVMDetermines`, `Driver.RefusalWork`, `Driver.ManifestRefusals`,
  `Backend.StackBound.Slice0` and `FinalRoots`. `--check` requires every module of `Concrete.lean`,
  as Lean's header parser reads it, to be in the theorem build or listed with a reason outside it,
  with negative controls of that check. V2, V4 and V6, whose builds stop in private lemmas of
  `LLVMDetermines` (`follow_result`, `follow_branch`), were `INCOMPLETE`; they now read as killed by
  the theorem build. That is a proof-script stop: `behaviors_of_bytes` states determinacy (equal
  emitted bytes, same behaviors), and whether it excludes V2, V4 or V6 is open.
- `tests.sh` records a failed build of an emitter's imports or its elaboration as a build, not as a
  failed check without a record. The runner reads a gate whose own build failed as one that ran no
  row, names those builds in the rows field, and refuses a build status that is not an exit status.
- C1's planted survivor moved from the LLVM emitter to the text LCB prints for the body, at the
  printer each supported host runs: LCB's AMD64 printer on x86_64-linux, its AArch64 printer on
  aarch64-linux (where the image check refuses the image-validated receipt but does not stop the
  build) and the verified path's rendering on aarch64-macos. The arm64 legs are not measured.
- C2 was not wrong: the row it stops at is a build the compiler must accept, refused by the replay
  comparison, as in round 13.
- The `expected` texts of V1 to V6 say what stops them since #374, naming private lemmas as such.
