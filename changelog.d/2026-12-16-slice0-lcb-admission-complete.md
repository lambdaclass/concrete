### Slice 0: LCB refuses the emitter's function body only at a job limit

`Driver.NoOverRefusal.body_admitted` (R-0759, ISS-0193): for every Memory program the registered
lowerings compute from a prepared slice-0 program, LCB's admission of the emitted function body
(`LeanCompilerBackend.Verified.validateSource`) refuses only at a job limit. With the SSA renaming
check's completeness, no validator refuses such a program other than for a resource limit. So
`accepted_or_stopped` leaves only acceptance, the digit limit and the budget stops, and
`no_internal_failure` holds. The rule IDs of those budgets await a ruling.

* `Backend.LCBComplete.Body` states the shape of the emitted body: words only, values numbered in block
  order, one earlier predecessor for every block but the entry, and each operand read in the block that
  defines it or on that one edge.
* `Backend.LCBComplete.validateSource_body`: the pinned package admits every such body within its
  limits. It is proved against the package's own definitions, which are unchanged.
* `Backend.LCBComplete.body_of_tree`: the emitter's body for a slice-0 program is one. Its control flow
  comes from the register lowering's derivation (`Memory.Slice0Shape.Lowers`).

No compiler behaviour changes.
