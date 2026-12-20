### Slice 0 closing records, part 2 (R-0743, R-0583, ISS-0208 to ISS-0211)

Results and measurements only, at main `b00910a40`. None of them is an owner ruling.

- Size ([R-0743](ROADMAP.md#r-0743), closure list
  [item 4](docs/decisions.md#decided-2026-12-06-before-slice1)): measured with
  `git diff --numstat --no-renames` over `.lean` files outside `legacy/` and non-Lean files under
  `scripts/`. Step 0 landed as the squash commit `114d739aa` (#290): from its parent `ecaac6268`
  it is Lean +76,317 net (+79,399/−3,082), +56,789 of it in the slice-budget unit. From
  `114d739aa` to `b00910a40` main adds Lean +207,378 net (+239,449/−32,071), about 5.0 times the
  41,677 reference, +122,266 (+146,832/−24,566) of it in the slice-budget unit, and +39,910
  (+45,730/−5,820) non-Lean lines under `scripts/`, +31,551 of them `.golden` files. Counted as
  the step estimates count, Lean and non-Lean lines under `scripts/` together, that is +247,288,
  above their +2k to +35k range. The interval holds all of main's work after step 0, including three slice 1 PRs; the row gives the
  figures without them. Re-planning the slice budgets is pending.
- [R-0583](ROADMAP.md#r-0583): the slice-0 rows are the 2026-12-04 rulings' (Memory → SSA
  validated, the other passes direct), each with its reason and the theorem the registered chain
  binds to its slot (`Concrete.Driver.slice0Binding`), such as `Concrete.BIR.Build.build_registered_sound`
  for SSA → BIR, which are not the scalar proofs the per-pass table in
  [Concrete/README.md](Concrete/README.md) cites. Open: that table carries no direct/validated
  label; no gate checks the classification; the table describes SSA → BIR as validated; the
  sealed registry labels `buildBIR` `.provedValidator`, against the ruling; and the rulings do
  not classify the elaborator, eligibility, typing, admission or LLVM emitter slots.
- `ssa-work-ticks`: the [user page](docs/slice0/README.md) now states what the limit meters (the
  SSA renaming check only, whose work `CheckM.needs` defines), that every unit drawn from it is
  spent by one of two charging primitives (`tick`, one unit, and `chargeCount`, a given number of
  units), that a charge larger than what is left is refused whole, the main kinds of charge, not a
  complete list (single ticks, including one per Memory instruction; comparisons and operand
  reservations made directly inside metered predicates; the binary length of each identifier
  incremented; name bytes; key encoding, the size probe of each key index, linear lookup in tables
  of up to eight rows and trie lookup in larger ones; dropped rows; cached binding facts), what
  draws on no limit (the front end counts its own work, compared with no limit; its aggregate bound
  covers front-end refusals only), and the `Profile.maxSSAWork` refusal.
- R-0583 also names the elaborator and typing bindings (`Concrete.Frontend.Validate.elaborator_sound`,
  `Concrete.Chain.typing_sound`) and records that the two routes run surface preparation in
  different edges: eligibility on the unchecked route, admission on the checked route.
- Four new open rows in [ISSUES.tsv](ISSUES.tsv) from the reviews of #379: ISS-0208 (a diff_fuzz
  comment overstates how replay keys round-trip), ISS-0209 (the orchestration check never checks
  that the gate fails when an input fails), ISS-0210 (the pin checks have no automated control) and
  ISS-0211 (the diff_fuzz README names a `pure ()` replacement that does not type-check).
