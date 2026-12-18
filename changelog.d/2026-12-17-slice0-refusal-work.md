### Charged work of a slice 0 front-end refusal (ISS-0124, ISS-0200, ISS-0203)

- The lexer no longer takes quadratic time on short string literals (ISS-0200): the string scanner returns the
  scalars it consumed, and the string arm does not measure the rest of the file. A 160 KB file of empty strings
  is refused in 0.07 s instead of 20.6 s. Tokens, spellings and refusals are unchanged: with the consumed
  scalars dropped, the string body and the token scanner are the ones before the fix on every input, refusals
  and offsets included (`Concrete.Lex.stringBody_eq_previous`, `Concrete.Lex.nextToken_eq_previous`), and
  `lex_projection` is stated against that scanner.
- The front-end fuzz runs one MiB of empty string literals among its size cases.
- The charged work of a front-end refusal is computed and bounded for every slice 0 source, at every
  profile and on both routes (`Concrete.Driver.RefusalWork.refusal_work`): the stages that ran, the refusing
  stage, its failure and the charges, at most `2500000 * (bytes + files) + 500000` in total before the Core checker.
  A Core-checker refusal has a factor of the logarithm more (ISS-0202).
- The compiled compiler runs the charged lexer, parser entry and elaborator
  (`Concrete.Lex.lexStream_eq_run`, `Concrete.ParserWork.parse_eq_run`, `Concrete.ElaborationWork.elaborate_eq_run`).
  Each root is the result of a `Concrete.BoundedWork`, which holds the charged function and the proof of its bound,
  and `refusal_work` charges the stages with the same bundles' functions and adds up their bounds, so the scan
  that runs is the scan whose charge is bounded. Every loop of the lexer and of the parser stage's own passes is
  a step of `Concrete.WorkLoop.run`, which holds the running total itself: no code of a loop receives its total,
  so a walk a step makes through a charged function is charged. The one loop that makes its own call, the
  elaborator's sum of terms, hands on a `WorkLoop.Total`, which the audit treats as a charge. The front end's
  part of the SSA metering audit checks the code the compiler builds: the driver runs these roots; no function
  they reach reads a charge's result or cost, takes it apart, holds it as data, leaves it unused on some path,
  hands it to a toolchain function whose result is not a charge, hands its total to code as a number, or ends
  it outside a root; and every loop they reach is reviewed. Not caught: a charge applied to a function value
  the code receives as an argument, when that function is a toolchain function, and a step that charges less
  than it does. Its controls (`scripts/checks/compiler/front_end_metering.lean`) include an uncharged walk read
  through a charge's result in the string loop, a walk to the end of the file at each token, which the bound
  proof refuses, that walk's total and the elaborator's dropped (`fun stop _`, `fun rhs _`), which the audit
  refuses, and the string arm before ISS-0200 put in the lexer's root, where the production arm's bound does
  not prove its own (no proof can: it exceeds that bound on some file, `Concrete.Lex.rescan_not_bounded`), or
  run there without the bound, which the audit refuses.
  Cost of `concrete build`, measured on the development host (2026-12-17) against the build before this work:
  - user plus system time, best of 15 interleaved runs, on the one-MiB fuzz sources: empty strings 0.30–0.31 s
    before and 0.30–0.33 s after, a comment 0.20–0.21 s and 0.18–0.19 s, identifiers 0.17–0.19 s and
    0.18–0.21 s, UTF-8 0.18–0.20 s and 0.15–0.16 s;
  - the 45 programs of `tests/slice0`, best of 5: 12.87 s before, 12.57 s after;
  - instructions: 3 to 14 % fewer on strings, comments, bad bytes and UTF-8, and 11 % more on identifiers and
    digits;
  - a 1.6 MB file of empty strings: 4 % fewer instructions and 10 % less memory, and 4 to 7 % more wall time
    (0.46 s before, 0.48–0.50 s after).
- The manifest recognizer's quadratic time within the 64 KiB manifest limit is recorded (ISS-0203).
