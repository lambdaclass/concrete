### Five checkers on slice 0's final roots (R-0762, in progress)

`Concrete/FinalRoots.lean` names slice 0's final theorem roots: one per published statement (the
premise catalog's composed source-to-LCB theorem and its image step, and the published end theorem
`Concrete.Driver.bytes_refines`, `Concrete.Premises.endTheorem`, at its registered byte statement),
each stating that proposition and proved by the theorem the catalog or the registered chain names.
The gate derives the root set from the catalog and the end theorem, and refuses the roots, or the
pinned statement closure, without the end theorem's root. `scripts/proofs/final_roots.lean` runs five checkers
on them in the form each checks: `leanchecker` and lean4lean replay the roots' `.olean` import
closure from an empty kernel environment, con-leche and nanoda check the roots' `leanexport` stream
(qualified first by `external.sh qualify`, the metadata, declaration-fidelity and forged-declaration
checks `external.sh`'s own exports go through), and `lake comparator`, sandboxed by `bwrap`,
compares each root's statement with `scripts/proofs/final_roots/Reference.lean`, checks the standard
axioms and replays the roots through Lean's kernel, whose refusal it reports by declaration. The reference's statement
closure, every definition the statements name included, is pinned by
`scripts/proofs/final_roots/reference.golden`, line for line, so a definition weakened in the
checkout is refused even though the comparator would accept it, and the comparator gives no verdict
unless the golden matches; the per-PR proof job checks that golden. `export_inventory.py` refuses a
record that repeats a key. Negative
controls (a weakened predicate, a corrupted proof, a weakened statement and a nonstandard axiom)
must each be refused by every checker that targets them, for the reason it targets; a refusal
counts only when the same checker accepts the honest roots in the same run. Each checker
run is limited to 12 GiB of address space. lean4lean, con-leche and nanoda are Nix derivations
(`nix/checkers.nix`); `leanchecker` and the comparator come with the pinned Lean release.
`.github/workflows/final-roots.yml` runs it on x86-64 and aarch64 runners and records each checker's
version, time and peak RSS against the commit. R-0762 is met when both architectures' records pass;
the cadence follows from their times.
