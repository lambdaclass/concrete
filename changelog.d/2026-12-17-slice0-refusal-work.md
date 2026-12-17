### Charged work of a slice 0 front-end refusal (ISS-0124, ISS-0200)

- The lexer no longer takes quadratic time on short string literals (ISS-0200): the string scanner returns the
  scalars it consumed, and the string arm does not measure the rest of the file. A 160 KB file of empty strings
  is refused in 0.08 s instead of 20.6 s. Tokens, spellings and refusals are unchanged
  (`Concrete.Lex.stringBody_spelling`, `lex_projection`).
- The front-end fuzz runs one MiB of empty string literals among its size cases.
