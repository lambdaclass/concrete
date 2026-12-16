### The slice-0 enumeration has a theorem (R-0756)

The exhaustive harness can now run an enumeration whose content is proved:
`scripts/checks/compiler/slice0_exhaustive.lean run --tokens N` runs every program of the slice-0
grammar with at most `N` tokens whose names and literals are the representatives of
`Exhaustive.Grammar.slice0Alphabet`. The four hand-chosen families stay (`--atoms N`, the default):
they hold token sequences outside the grammar, and no theorem describes them.

`Exhaustive.Grammar.enumeration_correct` (`ConcreteChecks/Exhaustive/GrammarText.lean`) holds for
every bound and every alphabet of identifiers and literals within the scanner's digit limit:

* sound: the registered lexer and slice-0 parser accept every enumerated text, within the bound, and
  the tree they return reads as the enumerated program;
* complete: every slice-0 source they accept, whatever its layout and comments, reads as a program
  with exactly its tokens, and that program is enumerated if it is within the bound and its names and
  literals are in the alphabet;
* no program and no text occurs twice.

`text_injective` and `text_parses` state that the canonical printing is injective and parses back to
the same program. The theorem is about which texts are enumerated; the comparison of the built
programs with the specification stays a test.

The list is not every program of the grammar up to the bound: the names are `main`, `f`, `a`, `b` and
the literals `0 1 127 128 255 256 1u8`. The header of `ConcreteChecks/Exhaustive/Grammar.lean` gives
the reason for each, the size measure (the number of tokens) and the reading of the grammar where
finding F2 is pending.

| tokens | programs | cases | built and run |
|-------:|---------:|------:|--------------:|
| 11 | 20 | 40 | |
| 13 | 200 | 400 | |
| 14 | 362 | 724 | 62 |
| 16 | 5,600 | 11,200 | 370 |
| 17 | 30,278 | 60,556 | 2,403 |
| 18 | 82,442 | 164,884 | 2,423 |
| 19 | 410,222 | 820,444 | 17,065 |
| 20 | 1,200,944 | 2,401,888 | 17,373 |

The numbers come from `count` (the specification's predictions); an empty cell was not computed. The
bound of the full run is the owner's to fix.

Estimated time of a full run, from costs measured on a shared 30-core x86_64 Linux machine with 6
builds at once (0.05 s for a refusal, 10.8 s for a checked build and 4.5 s for an unchecked one,
each with its two images), on the workflow's two shards of 6 jobs, without the builders' job. The
aarch64 column multiplies by 1.96, the ratio of the bound-4 runs of the workflow on the two runners
(CI runs 48800076313 and 48657135889, before builds hashed the library). None of these runs was made.

| tokens | x86-64 | aarch64 |
|-------:|-------:|--------:|
| 17 | 0.4 h | 0.8 h |
| 18 | 0.5 h | 1.1 h |
| 19 | 3.2 h | 6.3 h |
| 20 | 5.1 h | 10.0 h |

In a night of 8 hours the largest bound that fits on both runners is 19. At 21 tokens (5,735,378
programs) the refusals alone take more than 13 hours on x86-64.

### The exhaustive harness builds accepted programs again

Since `concrete build` writes receipts (#357), it reads the `.olean` library of the Lake build its
executable belongs to. The harness runs a private copy of the executable, which had no library
beside it, so every accepted program on the checked route ended in `TOOL-FAILURE` and was reported as
a mismatch; the harness's own `selftest` failed three checks at `ee25a67e`. The stage now links the
workspace's library beside the copy (`linkLibrary`). Structural cause: no check of a pull request runs
this harness (ISS-0192). At `--tokens 14` all 724 cases pass on x86_64 Linux.
