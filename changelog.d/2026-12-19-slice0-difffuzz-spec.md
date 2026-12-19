### The generated corpus against the specification (closure item 2, in process)

The `diff_fuzz` corpus gate now judges the registered compiler against the specification's
evaluator, `Exhaustive.specification`, which the exhaustive harness also uses
([README](scripts/checks/compiler/diff_fuzz/README.md#the-comparison-with-the-specification)).

- The gate checks 200 seeded cases, plus the repaired program of each mutated case, on both routes
  and both backends. The specification is run on the same bytes. The compiler's refusal is rendered
  as `concrete build` prints it, and its Memory and BIR carriers are evaluated. A refusal is judged
  by `Exhaustive.printsRefusal`, the predicate the exhaustive harness now shares, and a backend's
  limit line by `Exhaustive.backendLimitLine`.
- The generator's tree prediction must agree with the specification's outcome class. It does not
  decide the verdict.
- Sixteen planted controls go through the same comparison: eight on the compiler's side, five on
  the specification's and three on the demand. A seventeenth is shrunk through the reporting path.
- On 2026-12-19 there was no disagreement. 23 inputs stopped at the LCB value ceiling on the
  unchecked route. They are counted as declined and are not judged.
- Neither the emitted bytes nor the installed CLI are run. Closure item 2 is not recorded as met.
