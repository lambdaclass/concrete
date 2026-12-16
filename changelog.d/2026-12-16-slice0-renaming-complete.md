### Slice 0: the SSA renaming check accepts what the producer builds

`Driver.NoOverRefusal.RenamingWork.accepts` (R-0759, ISS-0193): for every Memory program the
registered lowerings compute from a prepared slice-0 program, on either route and at every profile,
the metered SSA renaming check of the register lowering's candidate, given the work it needs,
accepts. So that check stops such a run only at its work budget.

`Driver.NoOverRefusal.Unexcluded` loses its constructor for that check. Of the validators, only LCB's
admission of the function body is left without a completeness proof, so `ValidatorsComplete` in
`ConcreteChecks/WrongCompilerGaps.lean` is now about that one.

* `SSARenamingCheck.Passes` says that a check in `CheckM`, given the work it needs, succeeds with a
  value satisfying a postcondition. It composes through `bind` and mentions no budget.
* `Memory.Slice0Shape.Lowers` is the graph of the register lowering on a slice-0 body, one constructor
  per kind of statement. The proofs for the segment walk, the origins and the matching of additions
  are inductions over it.
* Additions that share an origin are covered: the producer emits the additions in the source's order
  with the source's origins and kinds, so the greedy matching is full.

The checker's behaviour is unchanged; the definitions the proofs name are no longer private.
