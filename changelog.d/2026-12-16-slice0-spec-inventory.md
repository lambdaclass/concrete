### The slice-0 specification runs on every example program

`docs/grammar/slice0-fixtures.json` now states, for each of the 97 programs under `tests/slice0` and for
each route, the full expected result: value and exit status, or the trap's kind, place and site, or the
refusal's stage, rule with revision, place and required slice. The places were worked out from the
decision record and the text of each program, not from a run. Rows that depend on a question the
decisions leave open name it under `pending`.

`slice0_exhaustive.lean inventory` compares every row with the specification, run on the file's exact
bytes, and then with `concrete build`, the unchecked builder and both native images. The two resource
limits the fixtures reach (the scanner's digit limit and the LCB backend's) are separate from the
source result. It plants one wrong expectation for each field and requires it to be reported under that
field. It runs in the required check `Slice 0 exhaustive (x86-64, 14 tokens)` and nightly on both
architectures.

The specification's lexical rules have no evaluator of their own. The check reads tokens with the
compiler's scanner through its correctness theorem (`Exhaustive.lexical_correct`).

The review record `docs/grammar/slice0-spec-review.md` is current with main and holds both independent
reviews of `6fd5ff4c`, each REJECT. ISS-0150 and ISS-0152 are closed. ISS-0195 is new: the unchecked
build of `lcb_value_limit.con` takes about four minutes to reach its limit.
