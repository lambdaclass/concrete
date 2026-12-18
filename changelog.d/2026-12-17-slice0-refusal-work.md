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
  Cost of `concrete build`, measured on the development host (2026-12-18) against the build before the loops
  moved onto `WorkLoop.run` (b78f23ef5):
  - user plus system time, best and median of 15 interleaved runs, on the one-MiB fuzz sources: empty strings
    0.29/0.30 s before and 0.43/0.44 s after, a comment 0.18/0.18 s and 0.22/0.23 s, identifiers 0.19/0.19 s
    and 0.20/0.21 s, UTF-8 0.15/0.16 s and 0.18/0.18 s, digits 0.18/0.18 s and 0.21/0.21 s; a 1.6 MB file of
    empty strings 0.48/0.48 s and 0.68/0.69 s; peak memory within 0.1 %;
  - the 45 programs of `tests/slice0`, best of 5: 1.80 s before and after;
  - instructions on 100 KB sources (callgrind, start-up included): 22 % more on empty strings, 16 % on a
    comment, 12 % on UTF-8, 8 % on digits, 7 % on identifiers. The loop's state is a tuple the compiled loop
    does not take apart, and a step that binds a charged call (the punctuation table's trial, the token's
    walk) builds the charge and the next state as objects where the threaded loop made a tail call.
- The manifest recognizer's quadratic time within the 64 KiB manifest limit is recorded (ISS-0203).
