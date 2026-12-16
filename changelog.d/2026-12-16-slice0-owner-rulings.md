### Three slice 0 rulings of 2026-12-16 recorded

Records only: no code, proof or gate changes.

- Checking LLVM images (R-0754, part B of milestone 3 and the LLVM clauses of its done-when) moves
  to [slice 1](docs/decisions.md#decided-2026-12-16-llvm-images-slice1). Slice 0 closes with its
  claims about LLVM images conditional on their named premises: those images are not independently
  checked. LCB images, on both routes, stay in slice 0. The final-binary stack bound for LLVM images
  and LLVM's part in R-0756 and R-0757 are unchanged; the record lists what they need without the
  moved work.
- R-0756's bound is the largest size whose full run, with both backends on both routes,
  [fits in one night](docs/decisions.md#decided-2026-12-16-exhaustive-bound). The number is fixed by
  measurement, which has not been made yet.
- Outside experts review slice 0 (R-0763)
  [after it closes and before release](docs/decisions.md#decided-2026-12-16-outside-review-last).
