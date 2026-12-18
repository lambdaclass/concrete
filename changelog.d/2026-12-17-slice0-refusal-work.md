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
  the elaborator's sum of terms is a step of `Concrete.WorkLoop.run`, except the reversal of a built list
  (`WorkM.reverse`, a reviewed loop whose cost is proved), which holds the running total itself and
  adds the charge each step returns: no code receives a loop's total. The sum of terms is a `run` whose step
  decodes each product with the decoder's own call; `WorkLoop.Total` and `Total.thread` are deleted. The front
  end's part of the SSA metering audit checks the code the compiler builds: the driver runs these roots, and
  in every function they reach a charge carrier (a value whose type mentions a charge anywhere: after arrows,
  inside a type of the project, under a type application) flows only where the audit allows it: returned or
  passed to a join point; given to a listed operation at an argument it runs (`bind`'s action and next
  function, `WorkM.attach`, a cast, `WorkLoop.run`'s step); given, in a full application, to a project
  function at a parameter whose declared type is a carrier, that function audited in turn; captured by a
  closure (a captured charge must be run by the closure on every path, and the closure itself run); or the
  bundle, built by `BoundedWork.mk` in any function and given to `BoundedWork.run` only in a root. A charge must be run on every
  path. Every other flow is refused with its own diagnostic: a carrier given to a local function, in a
  partial application (as an argument, or captured by the local function applied), to a generic or other
  non-carrier parameter, to a toolchain function (`Function.const` included), to an operation that is not
  listed, to a function value, to a constructor or held as data, projected or taken apart by a case, or
  given to code without a definition; a closure that does not run a charge it captures on every path; a
  read of a charge's result or cost; an end outside a root; and a variable whose type the audit does not
  know. Every `WorkLoop.run` must be given a listed step, by name or in a closure that applies it to all its
  arguments, and every other loop they reach is listed. The lexer's token loop and the elaborator's sum of
  terms give their steps that way, and the sum of terms' step matches on its state's fields rather than with
  an equation, so that no carrier is in a partial application. The audit checks the shape of the compiled
  code; it does not prove that a charge matches the work it stands for: a step, or a listed loop, that
  charges less than the work it does is not caught, nor is a charge given at a parameter whose type is a
  carrier only through a type computed from another argument (ISS-0205). Its controls
  (`scripts/checks/compiler/front_end_metering.lean`) include an uncharged walk read through a charge's
  result in the string loop, a walk to the end of the file at each token, which the bound proof refuses, the
  walk over each token's lexeme handed on as a number with its charge dropped (`fun stop _`), which the audit
  refuses, the reviewers' fallbacks that compute the string arm before ISS-0200 and keep only the fast arm's
  charge (through a polymorphic `prefer`, a closure that never runs, the fallback rule applied to that
  closure alone, a local polymorphic `prefer`, or thunks given to a selector whose parameters are generic
  functions), which compile with the bound and which the audit refuses, the same fallback computed inside
  its thunk, which passes, `Function.const`, a local polymorphic `pick`, an unused closure, an unlisted
  loop, and that string arm put in the lexer's root, where the production arm's bound does not prove its
  own (no proof can: it exceeds that bound on some file, `Concrete.Lex.rescan_not_bounded`), or run there
  without the bound, which the audit refuses.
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
  The carrier rule, measured against 9680ca028 on the same inputs: instructions (callgrind) on 100 KB
  sources of empty strings, a comment, UTF-8, digits and identifiers, and on a sum of 2,040 parenthesized
  terms that the Core checker refuses, within 0.002 %; user plus system time, best and median of 11
  interleaved runs on the one-MiB sources of round 7's own benchmark (other files than the fuzz sources
  above, so its figures are not comparable with theirs), the same before and after on empty strings (0.41/0.42 s), a
  comment (0.22/0.23 s) and identifiers (0.52/0.53 s), UTF-8 0.18/0.18 s before and 0.18/0.19 s after, and
  digits 0.50/0.51 s before and 0.52/0.53 s after (the same in 21 runs), where cachegrind counts the same
  instructions, cache misses and branch mispredictions on 100 KB of digits. The front end's audit file runs
  in 3.6 to 4.0 s instead of 4.1 to 4.5 s (five interleaved runs), because it scans each function once for
  all roots and both of its checks.
- The manifest recognizer's quadratic time within the 64 KiB manifest limit is recorded (ISS-0203).
