### The slice-0 enumeration in CI (R-0756)

The required check `Slice 0 exhaustive (x86-64, 14 tokens)` runs the harness's controls and every case
of the enumeration at 14 tokens (724 cases, both routes, both backends) for every pull request and
merge group. `slice0-exhaustive.yml` now also runs nightly on main, at 19 tokens, once on x86-64 and
once on aarch64, and the x86-64 run checks the three planted bugs. Its dispatch inputs name the space
(`tokens` or `atoms`) and the bound. The nightly bound is provisional: no run at 19 tokens has been
made, and the owner fixes the bound from a measured one. The time limits come from measured parts of
earlier runs and from local runs; none of the new jobs has run on its CI runner yet.
