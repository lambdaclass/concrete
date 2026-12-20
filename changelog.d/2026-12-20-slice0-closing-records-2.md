### Slice 0 closing records, part 2 (R-0743, R-0583, ISS-0208 to ISS-0210)

Results and measurements only, at main `b00910a40`. None of them is an owner ruling.

- Size ([R-0743](ROADMAP.md#r-0743), closure list
  [item 4](docs/decisions.md#decided-2026-12-06-before-slice1)): measured with
  `git diff --numstat --no-renames` over `.lean` files outside `legacy/` and non-Lean files under
  `scripts/`. Step 0 landed as the squash commit `114d739aa` (#290): from its parent `ecaac6268`
  it is Lean +76,317 net (+79,399/−3,082), +56,789 of it in the slice-budget unit. From
  `114d739aa` to `b00910a40` main adds Lean +207,378 net (+239,449/−32,071), +122,266
  (+146,832/−24,566) of it in the slice-budget unit, and +39,910 (+45,730/−5,820) non-Lean lines
  under `scripts/`, +31,551 of them `.golden` files: about 5.0 times the 41,677 reference. The
  interval holds all of main's work after step 0, including three slice 1 PRs; the row gives the
  figures without them. Re-planning the slice budgets is pending.
- [R-0583](ROADMAP.md#r-0583): the slice-0 rows are the 2026-12-04 rulings' (Memory → SSA
  validated, the other passes direct). The per-pass evidence table in
  [Concrete/README.md](Concrete/README.md) does not label rows direct or validated, and no gate
  refuses an unlabelled pass; both stay open.
- `ssa-work-ticks`: the [user page](docs/slice0/README.md) now states what the limit meters (the
  SSA renaming check only), what one tick is charged for, what is not charged, and the
  `Profile.maxSSAWork` refusal when the budget runs out.
- Three new open rows in [ISSUES.tsv](ISSUES.tsv) from the reviews of #379: ISS-0208 (a diff_fuzz
  comment overstates how replay keys round-trip), ISS-0209 (the orchestration check never checks
  that the gate fails when an input fails) and ISS-0210 (the pin checks have no automated control).
