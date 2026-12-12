### Slice 0 roots over the bytes `concrete build` reads, and front-end fuzzing (R-0760)

`Concrete.Driver.bytes_refines` and `Concrete.Driver.bytes_realizes_llvm` restate the driver theorems
(`run_refines`, `run_realizes_llvm`) with the bytes one slice-0 `concrete build` reads as their
input (`Concrete.Driver.BuildBytes`: the `SOURCE` argument, the root `Concrete.toml` or its absence,
and the source file). `bytes_refines` has one hypothesis, the success of the run on those bytes
(`BuildBytes.run`); `bytes_realizes_llvm` also takes the printer premise `P_registered_print` at the
profile the resolved manifest selects. Admission of the argument's bytes (`SourcePath.parse`,
which refuses every non-ASCII byte and so ill-formed UTF-8, then the `.con` rule `conFile`), the
manifest's resolution (`Driver.Project.resolve`) and loading the file as the single-file project
are inside the proof (`BuildBytes.run_ok`). The conclusion names the admitted path, the resolution
(which fixes the profile's SSA work limit) and the project of that path and the file's bytes. The
fixed statements are `Concrete.Premises.Slice0BytesToLCB` and `Slice0BytesLLVMRealizes`.

`concrete build` loads through the same definition. `selectBuild` runs `BuildBytes.loadVia` with
the CLI's reads, and `BuildBytes.loadVia_reads` proves, in every lawful monad, that it gives
`BuildBytes.load` of the argument's bytes and the bytes the reads return. On the checked route the
run on the bytes is `Driver.build` (`BuildBytes.run_checked`). What stays outside Lean is named by
`P_lean_runtime`: the argument reaches Lean as the `String` whose UTF-8 encoding is its bytes, and
the canonical-path check and the two reads return the files' current bytes.

`BuildBytes.front_total` gives the front end's verdict on every `BuildBytes`, accepted or not. The
load either refuses with a cited, located refusal (or the `.con` rule's usage refusal), or it
loads. A loaded input is then refused by the lexer with its registered lexical judgment, or it
lexes. A lexed input is then parsed by the slice grammar, or refused by the parser with a cited
cause located at the parser's span. `ConcreteChecks.FrontendFallback` checks the compiled code of
the loading, lexer, parser and surface decoder. It walks their compiled IR closure, closed values
included, and refuses every calling edge to a panic (`panic!`, `unreachable!`, a `!` accessor). It
then walks the kernel values of the project definitions that code is compiled from, which also
reaches `@[inline]` and zero-argument helpers, and refuses any one that returns `default`. Planted
controls cover each case. Two calls are admitted, by name: the sealed table verifier's
`groups[a]!` in `factChecks` and `groups[n]!` in `Layout.cellChecks`, which the parser's table
verification runs. `Concrete.Driver.factChecks_checked` and `cellChecks_checked` prove each index
in bounds on every input. Each admission names the exact compiled declarations making the call, and
it has controls for every condition it checks.

The theorem-chain gate registers the byte roots (`ChainEntry.bytes`). It compares each one with a
contract it writes itself over the bytes the CLI reads, requires `selectBuild` to load through
`BuildBytes.loadVia` alone, and pins `loadVia_reads` to its own statement, with seven controls.

`ConcreteChecks/StageInterfaces/Slice0Bytes.lean` applies the byte root to the production fixture's
bytes, inlined, on both routes; every terminating LCB execution returns 42. It does the same with a
present `Concrete.toml`. Controls change one byte sequence each:

- the last digit, which changes the guarantee to 43;
- an overlong encoding in a comment, refused by the lexer's decoder under `Lexed@2`;
- a non-ASCII path byte, refused by path admission's `nonAscii` rule;
- an unsupported manifest pin, refused at the pin.

`scripts/checks/compiler/frontend_fuzz.lean` is a seeded, bounded, Lean-only fuzz campaign in the
`gates` shard of `tests.sh`, compiled in its own workspace (`frontend_fuzz.toml`), since Lean's
interpreter stops at its recursion limit below the nesting depths it runs. Its corpus grows by front-end features: token-kind pairs, each
refusal rule with the token kind at its location, and outcome classes. It makes these comparisons
on both routes:

- the registered front end against the kernel-evaluable one;
- the compiler's Memory observation against the source semantics, exactly;
- the independent byte-to-verdict reference (`IndependentSpec.Slice0.run` against
  `Compare.existing`, by rule, offset and trap site, explained only by the recorded findings or
  the over-limit class);
- path admission against the specification's independent path rules.

Within per-category quotas, the linked `concrete` executable runs on refused and accepted inputs.
A refusal must match the rendered diagnostic exactly. On an acceptance, both images must end with
the specification's observation.

Size cases at nesting depth 200,000 and a one-MiB comment always run. Each has a variant that the
parser refuses at its last byte. A depth of 1,000,000 overflows the linked parser's stack; it is
recorded as the known case of the nesting-depth limit on `wip/slice0-audit-fixes`.

The independent reference runs on files up to 16 KiB, and the Lean legs run the unchecked route
on files up to 1,024 bytes. The second bound comes from a finding. On that route, the lowering
past the front end takes time superlinear in the number of additions, and the SSA work limit does
not bound it: 240 additions take 21 s, 481 take 356 s, against 0.5 s on the checked route. Each run
records that case.

A per-case deadline covers the native processes, and a hang is a check failure. Options that would
wrap are refused. The planted acceptance of two-, three- and four-byte overlong UTF-8 is checked
on fixed, otherwise valid inputs: the exact original refusal, then acceptance under the plant. It
is a test, not a proof.
