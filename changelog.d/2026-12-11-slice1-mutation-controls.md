### Slice 1: rule-breaking mutation controls (R-0499)

`ConcreteSpecEvidence/Slice1Mutations.lean` adds two admitted written programs, one ending in
`return` and one in `abort();`, and seven controls, each a single statement edit that breaks one
slice 1 rule: use after move, a linear read without `move`, `move` of a byte, a linear local live at
`return`, an unused local before `abort();`, a linear wildcard and unproven addition. For each
control, preparation elaborates the mutant and the checker refuses it with exactly the expected
refusal. The declarative `CoreRefused` holds for that refusal (`refusedWith_sound`, for every
program). The registered citation names the targeted rule, and the source semantics and Core
reach the recorded terminal: the fault the rule prevents, or the base's terminal for the three
static disciplines. A separate theorem shows that preparation refuses an undeclared destructured
struct under `StructDeclared`. The source helpers in `ConcreteSpec/Proofs/Surface1.lean`
(`Witness.program`, `bind`, …) become public so that the controls reuse them.
