### Slice 0 closing records, part 1 (R-0757, R-0756, R-0762, R-0746, ISS-0206)

Results recorded against their commits and runs. None of them is an owner ruling.

- Wrong-compiler catalogue (R-0757): the whole catalogue at `48b49f3f8`, #377's last code commit,
  on x86_64-linux exits 0. 44 ran, with no survivor and no valid program refused. C1 and C2 read as
  their controls require, and E2, the inert mutant, is not stopped. The run stands for main at
  `553c972e9`, since only a changelog fragment differs. The earlier run at `58bff04f4` exited 2:
  C1 failed and V2, V4 and V6 were `INCOMPLETE`, and #377 repaired it
  ([the closing run](docs/slice0/WRONG_COMPILER.md#the-closing-run-2026-12-19)). The catalogue now
  labels every private declaration it names, lemma or definition, as private. It also states exactly what C1 needs on
  aarch64-macos: no row or fixture may load a constant whose low halfword is 177. A scan of the
  tracked `.con` files finds none.
- Exhaustive enumeration at 19 tokens (R-0756): with harness v6, at `82d0cff2d`, every one of the
  820,444 cases passes on x86_64-linux (run 50397929999, `concrete-ci-2`, 5.0 h with the
  planted-bug job) and on aarch64-linux (run 50397934393, GitHub's arm runner, 12 h 25 min, longest
  shard 3 h 13 min). Two questions are left to the owner: how long "one night" is, which decides
  whether 19 is the bound, and whether the fixed names and literals count as every slice-0 program.
  ISS-0206 is closed. The planted-bug job's result stands for `553c972e9` by reading the code only;
  a run on the final candidate must replace that before slice 0 closes.
- Final roots (R-0762): run 50396879379 at `58bff04f4` passes on both architectures, with the same
  seven counted acceptances, and stands for `553c972e9`
  ([record](scripts/proofs/README.md#r-0762-eight-checkers-on-slice-0s-final-roots-qualified-on-the-lean-kernel-arena)).
  kefir and FrankenLean are left to the owner.
- ISA conformance (R-0746): the hardware job of merge-group run 50380439847 at `58bff04f4` reports
  0 mismatches on 6000 vectors and 4 images ([record](docs/slice0/isa-conformance.md#runs-and-results)).
  The Mac mini run is left to the owner.
- The user page lists the two harness-v6 runs ([page](docs/slice0/README.md)).
