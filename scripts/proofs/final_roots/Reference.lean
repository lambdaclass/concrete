import Concrete.Premises.Statements

/-!
# Reference statements of slice 0's final roots (ROADMAP R-0762)

What `lake comparator` holds each published root to, reviewed apart from any proof: the root's name
and its statement, as the type expression of `Concrete.FinalRoots` must be. Each root states one
proposition of `Concrete/Premises/Statements.lean` by name; the comparator also compares every
constant that statement names, transitively, between this module's environment and the judged one.
Both are built from the same checkout, so a change to those definitions is not caught here: this
module pins which proposition each root states, not that proposition's text. A change here is a
change to what slice 0 publishes and is reviewed as one.

`scripts/proofs/final_roots.lean` elaborates this file outside the sandbox (it is the trusted side
of the judgment), exports it with the toolchain's `leanexport` and hands the export to
`lake comparator --challenge-from-export`. The proofs are `sorry`: the comparator reads only the
statements, and this file is never part of a library.
-/

theorem Concrete.FinalRoots.slice0_source_to_lcb : Concrete.Premises.Slice0SourceToLCB := sorry

theorem Concrete.FinalRoots.slice0_source_to_lcb_image : Concrete.Premises.Slice0LCBImage := sorry
