/-! # Equation-lemma owner for the Lean core definitions project modules unfold (ISS-0085)

Lean realizes an equation lemma of a core definition in the first module that needs it, often with
match support private to that module, so two project modules that do so independently export one
theorem with different bodies. This module realizes, once, every such lemma that two project modules
would otherwise realize independently, and those modules import it. The import-fidelity census
(`scripts/checks/compiler/import_fidelity.sh`) refuses an exception row between two unsealed
project modules, so a new pair is fixed here, not listed.

Each lemma is realized with the owner form of the rd63 ruling, one line per name family; `eq_1`
realizes every `eq_<n>`. -/

#guard_msgs (drop info) in #print axioms List.any.eq_def
#guard_msgs (drop info) in #print axioms Nat.toDigitsCore.eq_def
#guard_msgs (drop info) in #print axioms Option.instBEq.beq.eq_1

/-- `List.scanAuxM.go` is private to `Init.Data.List.Scan.Basic`, so its equation lemmas have no name
a command here can resolve. `cbv` evaluates `List.scanl` through them and so realizes them (with
`List.scanl.eq_1`, `List.scanlM.eq_1` and `List.scanAuxM.eq_1`), as `cbv` proofs in the checks do.
An `example` would discard the realization; this theorem keeps it. -/
private theorem realize_scanAuxM_go : List.scanl (· + ·) 0 [1] = [0, 1] := by cbv
