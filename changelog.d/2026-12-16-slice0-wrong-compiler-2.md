### Wrong-compiler catalogue, round 12 (R-0757)

Five of the seven planted miscompilations nothing stopped are now stopped, each by a test and not by a proof:

- V6 (LLVM trap word right only for the first two sites) by a new registered row that traps at the twelfth
  of twelve additions. A second new row exits 200, a status between 128 and 254 that no row covered.
- N4 (x86-64 stack frame 8 bytes short) by a check of the assembly `concrete build` publishes: each function's
  frame must be a multiple of 16 bytes and hold every slot the function uses. The final-image checker does
  not see N4: it covers `aarch64-linux`, where N4 changes no byte.
- P4, P5 and P6 (the replay comparison or the retained-file check removed) by controls that run the
  production build with a misbehaving linker. Those mutants never changed the published files, only whether a
  build that does not reproduce, or a file changed after its digest was taken, is refused.
  `Native.buildSelection` takes its process effects as an argument for this; every build uses the default.

V4 and E2 are still not stopped. They change nothing a slice-0 build produces.

Repaired on the way: the runner's source-range helper failed whenever a build had errors in two files;
`row_coverage.lean` and the missing theorems' file had stopped elaborating. `--check` now runs the first; the
second is now `ConcreteChecks/WrongCompilerGaps.lean`, which `lake build` elaborates. The
runner takes the caller's `LEAN_NUM_THREADS` and runs named mutants in the order named. Verdicts, commits and
the mutants still without one are in [the catalogue](docs/slice0/WRONG_COMPILER.md#revision-measured).
