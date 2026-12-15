### Slice 0's closure rulings of 2026-12-07 and 2026-12-14 recorded

Records only: no code, proof or gate changes.

The owner's 2026-12-14 rulings change what slice 0's closure waits for.

- The from-source toolchain (R-0761) moves to
  [after slice 0](docs/decisions.md#decided-2026-12-14-toolchain-after-slice0). Its ARM hosts will
  be rented servers, not available yet.
- The rest of parser fuzzing (R-0760) moves to
  [after slice 0](docs/decisions.md#decided-2026-12-14-parser-fuzzing-after-slice0); the
  source-byte roots are done for slice 0.
- The x86 hardware check (R-0746) moves to
  [after slice 0](docs/decisions.md#decided-2026-12-14-x86-hardware-after-slice0); slice 0 keeps the
  aarch64-linux increment.
- R-0762 stays in slice 0 and
  [gains four checkers](docs/decisions.md#decided-2026-12-14-more-lean-checkers) (kefir, Tenet,
  nano-lean and FrankenLean, none on main yet), with the Lean Kernel Arena tests as the
  qualification gate.
- Six non-reproducible nixpkgs derivations are
  [recorded, not patched](docs/decisions.md#decided-2026-12-14-nixpkgs-nondeterminism) (ISS-0188).

The owner's [2026-12-07 closure conditions](docs/decisions.md#decided-2026-12-07-closure-items),
until now only in the coordinator's plan, are in R-0743's closure step: specification review and
testing, differential random testing, a reproducible signed release binary with provenance,
installation via Nix only, a user page, and file:line:column diagnostics. `concrete --version` is to
show 0.1.0. Versioning promises were dropped.

A [coordinator rule](docs/decisions.md#decided-2026-12-14-review-rounds) limits each item to three
review rounds and requires every brief to state its blocking threat model.
