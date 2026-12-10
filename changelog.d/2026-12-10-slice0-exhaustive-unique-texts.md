### Exhaustive harness: each source text enumerated once

The slice-0 exhaustive enumeration (`ConcreteChecks/Exhaustive/Programs.lean`) listed 595 programs
twice per route at bound 3: G's 66 programs without extra parentheses are family-A programs, S
repeats 493 texts among its own defects, and 36 T mutations spell an S or an A program. `programs`
now keeps each source text (`Program.text`) once, at its first row in the order A, G, S, T, which
also replaces T's own deduplication (67 repeats). Bound 3 has 32,790 cases (was 33,980) and bound 4
has 572,790 (was 573,980). Case ids and the space hash change, so logs move to version
`slice0-exhaustive v4`. A `selftest` control checks that every source text of bound 3 occurs once
per route.
