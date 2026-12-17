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
- The compiled compiler runs the charged lexer, parser entry and elaborator, with the charge dropped
  (`Concrete.Lex.lexStream_eq_run`, `Concrete.ParserWork.parse_eq_run`, `Concrete.ElaborationWork.elaborate_eq_run`):
  the scan that is counted is the scan that runs. The SSA metering audit checks this on the compiled code
  of the driver, and that the code these functions reach makes no list walk outside a reviewed charge.
  `concrete build` is no slower on the one-MiB fuzz sources (within 10 ms) and on `tests/slice0`.
- The manifest recognizer's quadratic time within the 64 KiB manifest limit is recorded (ISS-0203).
