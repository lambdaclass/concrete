### Charged work of a slice 0 front-end refusal (ISS-0124, ISS-0200, ISS-0203, ISS-0204, ISS-0205)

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
  that runs is the scan whose charge is bounded. Every loop of the lexer, of the parser stage's own passes and
  the elaborator's sum of terms is a step of `Concrete.WorkLoop.run`, which holds the running total itself and
  adds the charge each step returns: no code receives a loop's total. The sum of terms is a `run` whose step
  decodes each product with the decoder's own call; `WorkLoop.Total` and `Total.thread` are deleted. The front
  end's part of the SSA metering audit checks the code the compiler builds: the driver runs these roots, and
  in every function they reach a charge flows only where it is run on every path (returned; `bind`'s first
  action, `WorkM.attach` or a cast; a project function's own charge parameter, audited in turn; a closure
  that runs it and is itself run). Every other flow is refused with its own diagnostic: a closure that does
  not run on every path, a generic parameter, a toolchain function (`Function.const` included), an
  operation that is not listed, a function value, a data structure, code without a definition, a read of
  its result or cost, or an end outside a root. Every `WorkLoop.run` must be given a listed step, and every
  other loop they reach is listed. Not caught: a step, or a listed loop, that charges less than the work it
  does (ISS-0205). Its controls (`scripts/checks/compiler/front_end_metering.lean`) include an uncharged walk
  read through a charge's result in the string loop, a walk to the end of the file at each token, which the
  bound proof refuses, that walk's total dropped (`fun stop _`), the reviewers' fallbacks that compute the
  string arm before ISS-0200 and keep only the fast arm's charge (through a polymorphic `prefer`, or a closure
  that never runs), which compile with the bound and which the audit refuses, the same fallback computed
  inside its thunk, which passes, `Function.const`, an unused closure, an unlisted loop, and that string arm
  put in the lexer's root, where the production arm's bound does not prove its own (no proof can: it exceeds
  that bound on some file, `Concrete.Lex.rescan_not_bounded`), or run there without the bound, which the
  audit refuses.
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
  The allow-list and the sum of terms on `WorkLoop.run`, measured against 57dd0317e on the same inputs: user
  plus system time, best of 15 interleaved runs in each of two campaigns, 0 to 2 % more in the first and 1 to
  4 % in the second (one MiB of empty strings 0.430 to 0.435 s, then 0.432 to 0.450 s), on one MiB of empty
  strings, 1.6 MB of empty strings, a one-MiB comment, identifiers, UTF-8 and digits; instructions (callgrind,
  deterministic) on 100 KB sources of each of these kinds within 0.01 %, and 0.06 % more on a sum of 8,001
  parenthesized terms, which runs the changed sum of terms; the 45 programs of `tests/slice0`, best of 5:
  1.71 s before and 1.69 s after.
- The manifest recognizer's quadratic time within the 64 KiB manifest limit is recorded (ISS-0203).
