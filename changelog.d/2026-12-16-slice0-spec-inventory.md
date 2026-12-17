### The slice-0 specification runs on every example program

`docs/grammar/slice0-fixtures.json` now states, for each of the 97 programs under `tests/slice0` and for
each route, the full expected result: value and exit status, or the trap's kind, place and site, or the
refusal's stage, rule with revision, place and required slice. The places were worked out from the
decision record and the text of each program, not from a run. Rows that depend on a question the
decisions leave open name it under `pending`. The questions, and the property of a row that makes it
depend on one, are data of the same file, so no comparison or control of the check is written for one
answer. A question or reason without text, and a question that names an unregistered rule revision, are
refused. The file also gives the reason for every registered slice-0 rule that no program shows.

`slice0_exhaustive.lean inventory` compares every row with the specification, run on the file's exact
bytes, and then with `concrete build`, the unchecked builder and both native images. The two resource
limits the fixtures reach (the scanner's digit limit and the LCB backend's) are separate from the
source result. It plants a wrong value in every field it reports and requires exactly that field to be
reported. A refusal is also held to the stage its printed line opens with, so an encoding refusal and a
lexical one, which cite the same rule, are told apart; logs of the enumeration move to
`slice0-exhaustive v6`. It runs in the required check `Slice 0 exhaustive (x86-64, 14 tokens)` and nightly on both
architectures.

The specification's lexical rules have no evaluator of their own. The check reads tokens with the
compiler's scanner through its correctness theorem (`Exhaustive.lexical_correct`). The lemmas it needs about the
scanner moved from `Concrete/Parse.lean` and `Concrete/Driver/Refusals.lean` to
`Concrete/Lex/SourceTokens.lean`, so the harness does not import the source-to-Core proofs, which the
nightly planted evaluator bug breaks; the harness refuses to build if it does.

The review record `docs/grammar/slice0-spec-review.md` is current with main and holds both independent
reviews of `6fd5ff4c`, each REJECT, with the state of every finding and eight questions for the owner. ISS-0150 and ISS-0152 are closed. ISS-0196 is new: the unchecked
build of `lcb_value_limit.con` takes about four minutes to reach its limit. ISS-0197 is new: the
inventory's `unit` and `later` fields are written by hand and not derived.
