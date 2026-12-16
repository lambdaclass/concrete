### Slice 0: what the production run does with a program no rule forbids

`Driver.NoOverRefusal.accepted_or_stopped` (R-0759), on both routes and at every profile: a slice-0
source `Forbids` names under no rule is accepted or stops at a named budget. The production run
(`Driver.run`) refuses a program that respects every decided rule only for a size or work limit. The
other steps of `concrete build`, such as its source limits and native tools, are outside the theorem.

* The budgets are the scanner's digit limit, the SSA checker's work, BIR frame slots, trap sites and
  the LCB job limits. Their rule IDs await an owner ruling, so the theorem names each budget and cites
  no rule as decided. Each stop states the measurement of the run's own program and that it exceeds the
  limit (`BudgetStop`): the work its SSA renaming check needs, its SSA's frame slots, its BIR's trap
  sites, or a size of its LCB body job.
* The validators refuse nothing else: the metered SSA renaming check and LCB's admission of the function
  body (`validateSource`) are proved complete on slice 0 (the entries on each), and the rest of the job
  validator accepts every job the emitter builds.

`no_internal_failure` gives the same for the CLI's exit class: it reports no failure of that run on a
slice-0 source as internal (exit 4).

Supporting proofs:

* `Memory.Slice0Shape` gives the exact MIR and Memory a scoped slice-0 program lowers to, the shape
  of its SSA segment (`SegOk`), and a proof that the producer's candidate is `SSA.WF`
  (`ssaWF_memoryOf`).
* `BIR.Slice0Supported`: the backend feature scan and the LCB linking check accept every BIR program
  built from such a segment, on both backends.

* `SSARenamingCheck.Meters`: every check in `CheckM` needs a definite amount of work, stops with the work
  rule on any smaller budget, and from there on gives one result whatever the budget, never a refusal
  under the work rule. The proof is a field of `CheckM`, so every check has it.
* `Backend.LCBLimits.validateJob_limit`: a job-limit refusal by the pinned LCB validator states a size
  of that job's own body, above the limit it reports. `LCBLimits.bodyJob_refusal` and
  `EmitLCB.validateJobs_body`: the validator refuses an emitted program only where body admission refuses
  its body.

The gaps file did not elaborate on main: its control built a manifest's settings with two of four
fields. It is now the module `ConcreteChecks/WrongCompilerGaps.lean`, so the default `lake build`
elaborates it.
