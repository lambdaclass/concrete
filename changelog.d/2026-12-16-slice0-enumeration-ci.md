### The slice-0 enumeration in CI (R-0756)

The required check `Slice 0 exhaustive (x86-64, 14 tokens)` runs the harness's controls and every case
of the enumeration at 14 tokens (724 cases, both routes, both backends) for every pull request and
merge group. `slice0-exhaustive.yml` now also runs nightly on main, at 19 tokens, once on x86-64 and
once on aarch64, and the x86-64 run checks the three planted bugs. Its dispatch inputs name the space
(`tokens` or `atoms`) and the bound. The nightly bound, 19, is an estimate: the owner's rule is the
largest size whose full run fits in one night
([2026-12-16](../docs/decisions.md#decided-2026-12-16-exhaustive-bound)), and no run at 19 tokens has
been measured. The time limits come from measured parts of
earlier runs and from local runs; of the new jobs only the pull-request one has run on its CI runner
(about 24 minutes).

The harness refuses an option it does not have, one given twice and one without a value; before,
`--tokens 7 --tokens 19` ran 7 and `--tokens` alone ran the default families. `run` refuses a shard that
holds no case and `summary` a space that holds none, so a run of nothing is no longer a pass; `count`
still counts such a space.
