# Memory-to-SSA renaming certificate timing

R-0744 / R-0743 step 5 measurement spike. Measured revision
`18abc8ea54297a9f5ec86f192e0575a98887ad83`, Lean 4.35.0, Linux
6.8.0-147-generic x86_64, AMD Ryzen 9 9950X3D (16 cores, 32 threads), 251 GiB
RAM, `LEAN_NUM_THREADS=4`. Run this command from the repository root to reproduce the sweep.

```sh
nix develop --command env LEAN_NUM_THREADS=4 scripts/proofs/ssa-cert-bench.sh 16 12 3 2
```

Each function has two diamonds, 12 incoming virtual `u8` roots at the
arms, a materialized scratch slot, two checked branch conditions and four
residual adds. The two arms of each diamond share the residual add's origin.
The static checker visits both arms. Increasing the number of functions from
16 to 128 makes the source instruction count exactly 8×. Root and source
block IDs differ across functions so kernel conversion cannot reuse a
completed reduction of an identical function. The functions are independent.
This sweep measures whole-program volume at fixed function and live-in width.
It does not measure growth within one large CFG or with widening live-in sets.

The harness calls `buildSSA` on each generated Memory program, then projects
the actual stored blocks, instruction origins and operand sites. The entry
witness comes from `computeBlockPlans`. The check walks the stored blocks in
producer order, follows edges through their glue blocks to the successor's
entry slots, and consumes exactly one checked pair and its trap/continuation
per residual occurrence. The association list and trie share the same
block map and checker. The compact projection covers root-level scalar
operations used by the fixture. Calls, projected places, linear moves and
edge operands are outside this spike. A step-5 validator still needs a
soundness argument connecting its checking representation to stored typed IR.

Each row summarizes three processes. “Produce” includes fixture generation,
`buildSSA`, entry plans and scalar projection. Quote/install includes building
the closed Lean expression and admitting its definition. Compiled and kernel
timings both exclude these costs. Compiled evaluation uses Lean's `#eval`
runtime. Kernel timing covers a single `addDeclCore` of
`Eq.refl true` against `check payload = true`, from a fresh environment
with the closed payload already installed. Peak RSS is the maximum process
RSS across the three samples and includes Lean imports and payload construction.
The instruction denominator counts stored Memory body operations and
terminators, including lifetime markers, and excludes SSA-only glue.

| Environment | Functions | Memory instructions | Produce (s) | Quote/install (ms) | Compiled (ms) | Kernel (s) | Kernel (ms/instruction) | Peak RSS (GiB) |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| Association list | 16 | 1,408 | 0.838 | 8.19 | 5.60 | 1.721 | 1.222 | 2.25 |
| Association list | 128 | 11,264 | 7.430 | 68.81 | 46.20 | 15.332 | 1.361 | 5.63 |
| Trie | 16 | 1,408 | 0.843 | 7.98 | 12.59 | 2.202 | 1.564 | 2.37 |
| Trie | 128 | 11,264 | 7.381 | 68.71 | 129.95 | 23.073 | 2.048 | 7.55 |

| Environment | Per-pair kernel ratios (8n/n) | Median | Leave-one-pair-out medians |
| --- | --- | ---: | --- |
| Association list | 8.91×, 8.52×, 9.81× | 8.91× | 8.71–9.36× |
| Trie | 10.84×, 10.44×, 10.96× | 10.84× | 10.64–10.90× |

The association list is below [R-0550’s 10.5× reference](../../../ROADMAP.md#r-0550)
and the trie is above it, including after each leave-one-pair-out check.
Both representations stay below 3 ms per instruction in every sample.
Compiled and kernel checkers accepted the pristine control and rejected the
same producer output with only the first overflow trap’s origin changed.

Use the association list for step 5 at the measured live-in width. It had
lower compiled time, kernel time and process RSS. Extend the measurement
across live-in widths before using these results to settle a general
representation. Association-list lookup grows with the number of retained
bindings. The trie also traverses more bits as IDs grow. If wider blocks
exceed 3 ms per instruction or cross the scaling limit, measure a trie with
function-local dense root keys and separate entry-map construction from
renaming replay to identify which work drives kernel cost.
