### The generated corpus against the specification (closure item 2, in process)

The `diff_fuzz` corpus gate now judges the registered compiler against the specification's
evaluator, `Exhaustive.specification`, which the exhaustive harness also uses
([README](scripts/checks/compiler/diff_fuzz/README.md#the-comparison-with-the-specification)).

- The gate checks 200 seeded cases, plus the repaired program of each mutated case, on both
  backends, and on both routes except the four boundary chains, which run on the checked route only.
  The specification is run on the same bytes. The compiler's side is `Driver.buildCarriers`, the
  checks of `concrete build` in their order (on the checked route its refusal is
  `Driver.buildRefusal`, `buildCarriers_checked`): a refusal is rendered as `concrete build` prints
  it, else the run's Memory and BIR carriers are evaluated. A refusal is judged by
  `Exhaustive.printsRefusal`, which the exhaustive harness shares from the new
  `ConcreteChecks/Exhaustive/Print.lean`.
- An LCB limit stop passes only where a size of the emitted body (`Backend.LCBLimits.sizes`, proved
  to list exactly `BodySize`) is above its limit on a program the specification gives a return or a
  trap. Any other limit stop is a disagreement. `Driver.handoff` gives the emitter's input of a run
  (`carriers_handoff`), so the body is measured without a second run.
- The generator's tree prediction must agree with the specification's outcome class, and on the
  boundary chains with the size above its limit. It does not decide the verdict.
- 21 planted controls go through the same comparison and must report exactly the planted subjects:
  real results changed in one field, replaced by another case's real result, or the compiler run at
  an SSA work budget of 1, and the scanner and sizes that `demandOf` reads. Three more go through
  the reporting path. Every failing input is shrunk on its failing route and backend until a
  deadline inside the gate's bound. A repaired program has its own replay key
  (`slice0-v2:<campaign>:<index>:repaired`).
- On 2026-12-19 there was no disagreement. 26 inputs stopped at an LCB limit as predicted: the three
  checked boundary chains, and 23 on the unchecked route (ISS-0207).
- Neither the emitted bytes nor the installed CLI are run. Closure item 2 is not recorded as met.
