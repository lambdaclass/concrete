### Exhaustive harness: each source text enumerated once

The slice-0 exhaustive enumeration (`ConcreteChecks/Exhaustive/Programs.lean`) listed 595 rows
per route at bound 3 whose source text an earlier row already had. They repeat 449 distinct texts,
13 of which occurred 12 times. Of the 595 rows, 66 are G programs without extra parentheses that
are family-A programs, 493 are S defects that repeat another S defect, and 36 are T mutations that
spell an S or an A program. `programs`
now keeps each source text (`Program.text`) once, at its first row in the order A, G, S, T, which
also replaces T's own deduplication (67 repeats). Bound 3 has 32,790 cases (was 33,980) and bound 4
has 572,790 (was 573,980). Case ids and the space hash change, so logs move to version
`slice0-exhaustive v4`. A `selftest` control checks that every source text of bound 3 occurs once
per route.
