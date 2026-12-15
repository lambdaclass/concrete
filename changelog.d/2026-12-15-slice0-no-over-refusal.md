### Slice 0: what the production run does with a program no rule forbids

`Driver.NoOverRefusal.accepted_or_stopped` (R-0759), on both routes and at every profile: a slice-0
source `Forbids` names under no rule is accepted, or stops at a named budget, or is refused by one of
two validators whose completeness is not proved.

* The budgets are the scanner's digit limit, the SSA checker's work, BIR frame slots, trap sites and
  the LCB job limits. Their rule IDs await an owner ruling, so the theorem names each budget and cites
  no rule as decided.
* The two validators (`Unexcluded`) are the metered SSA renaming check, refusing other than for its
  work budget, and the LCB job validator, refusing other than for a job limit.

So "no over-refusal" is not proved in full. `internal_unexcluded` gives the same for the CLI's exit
class: a run on a slice-0 source reported as internal (exit 4) is one of those two refusals.
`NoInternalFailure` stays in `wrong_compiler_gaps.lean`, with a proof that it follows from
`ValidatorsComplete`, the statement that neither validator refuses the producers' output.

Supporting proofs:

* `Memory.Slice0Shape` gives the exact MIR and Memory a scoped slice-0 program lowers to, the shape
  of its SSA segment (`SegOk`), and a proof that the producer's candidate is `SSA.WF`
  (`ssaWF_memoryOf`).
* `BIR.Slice0Supported`: the backend feature scan and the LCB linking check accept every BIR program
  built from such a segment, on both backends.

The gaps file did not elaborate on main: its control built a manifest's settings with two of four
fields. No gate elaborates that file.
