### Slice 0 closing records, part 3 (R-0757, R-0756, R-0743 item 4, ISS-0165, ISS-0166, ISS-0172)

These are results on the final candidates, and none is an owner ruling. Main is `a42ae717f`. It differs
from `b00910a40` (#379 as merged) only in the four record files #380 changed (`ISSUES.tsv`,
`ROADMAP.md`, a changelog fragment and `docs/slice0/README.md`). No step of the wrong-compiler run or of
the exhaustive workflow reads those files, so their `b00910a40` results stand for `a42ae717f` by that
argument, not by a rerun. Main's CI run on `a42ae717f` (50605023577) was `cancelled`: the job "Tests
(x86-64, gates)" exceeded its 60-minute limit, and "Landing gates" then failed. It is not counted as a
pass, and none of the evidence below depends on it.

- [R-0757](ROADMAP.md#r-0757): a new closing run of the whole wrong-compiler catalogue at `b00910a40`
  ([record](docs/slice0/WRONG_COMPILER.md#the-closing-run-at-b00910a40-2026-12-20)) on x86_64-linux took
  3 h 54 min and exited 0: 44 run, 0 survivors, 0 valid programs refused, C1 and C2 as their controls
  require, and E2 not stopped (the known inert mutant). Every verdict is the same as in the run at
  `48b49f3f8`. This run supersedes that one because #379 changed compiler code.
- [R-0756](ROADMAP.md#r-0756): two full exhaustive runs at 19 tokens on `b00910a40`, both `success`.
  On x86_64-linux, run 50571043958 on `concrete-ci-2` took 4 h 23 min from the start of the builders to
  the end of the last shard, and its planted-bug job passed. On aarch64-linux, run 50571042268 on GitHub
  `ubuntu-24.04-arm` took 13 h 04 min, its longest shard 3 h 11 min, and its planted-bug job was
  `skipped` (it runs on x86-64 only). The nightly x86_64-linux run 50547823216 on `5d511ff06` was also
  `success`. R-0756 is not marked met: what "one night" means and the fixed names and literals are still
  open owner questions, and the aarch64-linux run took over 12 h. The times are added to the
  [user page](docs/slice0/README.md)'s table and to the row.
- Clean-host README run ([R-0743](ROADMAP.md#r-0743), closure list
  [item 4](docs/decisions.md#decided-2026-12-06-before-slice1)): the commands of the
  [user page](docs/slice0/README.md#a-clean-host-run-2026-12-20) and the package build were followed at
  `a42ae717f` on `concrete-ci-2`, in a fresh clone with a fresh `HOME` and an already populated Nix store.
  The page records each step's wall time, peak memory and result, the kernel's times and heartbeats in
  `concrete verify`, the binary sizes, and the toolchain (Lean 4.35.0, clang 21.1.8). It does not cover
  the AArch64 Linux or Apple Silicon macOS hosts, the unchecked route, SSA ticks (no output reports them)
  or CI step times, so that clause of item 4 is not met.
- [ISSUES.tsv](ISSUES.tsv): ISS-0165, ISS-0166 and ISS-0172 are closed as fixed. The evidence is the code
  at `b00910a40` and main's CI run 50570836106 on it (`success`): the jobs "Nix package" on
  aarch64-darwin, aarch64-linux and x86_64-linux and "Slice 0 trusted base" (gate 9) on aarch64-macos and
  x86-64 all passed. No control runs a policy child that exits nonzero with an empty stderr (ISS-0165),
  and which files the Darwin policy pins was not read from a built policy (ISS-0166). Each row says so.
  The package's source file set (`nix/concrete.nix`) includes none of the four files #380 changed. Gate 9
  is different: it reads `docs/slice0/README.md` through `premise_catalog.lean`, so its result is not
  carried over to `a42ae717f`. The issues close on `b00910a40`'s code, which `a42ae717f` carries
  unchanged. In the cancelled run 50605023577 on `a42ae717f`, both gate-9 jobs and the three package jobs
  also passed.
