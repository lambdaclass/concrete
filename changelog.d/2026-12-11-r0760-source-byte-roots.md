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
the CLI's three reads, now named definitions: `BuildBytes.cliLocate` (the canonical-path check),
`cliReadManifest` and `cliReadSource`. `BuildBytes.loadVia_reads` is a theorem in `IO`, over the
worlds the reads run in. When the reads, run in turn, return a place, a manifest and a source,
`loadVia` returns `BuildBytes.load` of the argument's bytes and those bytes. `BuildBytes.loadCli_reads`
is that theorem at the CLI's own reads. On the checked route the run on the bytes is
`Driver.build` (`BuildBytes.run_checked`). What stays outside Lean is named by `P_lean_runtime`,
which cites `loadCli_reads`: the argument reaches Lean as the `String` whose UTF-8 encoding is its
bytes, and the runtime runs the three reads as their definitions state, returning the files'
current bytes, unchanged between the reads.

`BuildBytes.front_total` gives the front end's verdict on every `BuildBytes`, accepted or not. The
load either refuses with a cited, located refusal (or the `.con` rule's usage refusal), or it
loads. A loaded input is then refused by the lexer with its registered lexical judgment, or it
lexes. A lexed input is then parsed by the slice grammar, or refused by the parser with a cited
cause located at the parser's span. `ConcreteChecks.FrontendFallback` checks the compiled code of
the loading, lexer, parser and surface decoder. It walks their compiled IR closure, closed values
included, and refuses every calling edge to a panic (`panic!`, `unreachable!`, a `!` accessor). The
rule is structural: the IR already contains inlined helpers and instance methods, `@[specialize]`
copies, `partial` definitions' compiled bodies and `@[implemented_by]` and `@[csimp]` replacements,
and no bound proof allows a call. It then walks the kernel values of the project definitions that
code is compiled from, which also reaches `@[inline]` and zero-argument helpers, and refuses any one
that returns `default`; a definition counts as project code by the module that declares it, so a
private or root-level one is walked too. Planted controls cover each case, and the reviews' probes
against earlier admissions (an unguarded read, `@[inline]`, `@[specialize]` and
`partial` helpers, a `GetElem?` instance whose `getElem!` reads another array) are each refused.
One exception remains, a finding for the next reseal, which the trusted base names under
`P_lean_compiler`: the sealed table verifier's `groups[a]!` in `factChecks` and `groups[n]!` in
`Layout.cellChecks`, which the parser's table verification runs and which cannot be rewritten
without a sealed edit. It covers exactly the three compiled declarations making those calls, each
pinned by the SHA-256 of its printed IR, and only sites in the sealed verifier's module. The check
generates each access's bound obligation from the sealed definition itself, and
`Concrete.Driver.factChecks_bound` and `cellChecks_bound` state exactly those obligations, so each
index is in bounds at every evaluation of that access. That the one call in each pinned declaration
is that access is read off the pinned IR, not derived.

The theorem-chain gate registers the byte roots (`ChainEntry.bytes`). It compares each one with a
contract it writes itself over the bytes the CLI reads. It requires `selectBuild`, and each of
its auxiliary declarations, to be syntactically the gate's restatement of the whole selection
(`TheoremChainContracts.cliSelect`), with the CLI's three reads each definitionally equal to the
gate's restatement of it and no `@[implemented_by]` or `@[extern]` replacing the compiled code. So
the selection loads once, through `loadVia` on the argument's UTF-8 bytes with those reads, runs
the source phase on the loaded input, and selects the target profiles at the loaded manifest's SSA
work limit. It pins `loadCli_reads` to its own `IO` statement (`cliReads`). It has fourteen
controls. Six are copies of `selectBuild` with one constant replaced: the source read returns a
fixed program (Codex's `return 99`), the manifest read reports no manifest, another input is
compiled than the one loaded, the SSA work limit ignores the manifest (Codex's probe), the loading
runs beside `loadVia`, and the argument's bytes are replaced. Two load a second time with the
`return 99` read, unconditionally or on the LLVM request only (agy's probes). One is the production
code with `@[implemented_by]` set to another selection.

`ConcreteChecks/StageInterfaces/Slice0Bytes.lean` applies the byte root to the production fixture's
bytes, inlined, on both routes; every terminating LCB execution returns 42. It does the same with a
present `Concrete.toml`. Controls change one byte sequence each:

- the last digit, which changes the guarantee to 43;
- an overlong encoding in a comment, refused by the lexer's decoder under `Lexed@2`;
- a non-ASCII path byte, refused by path admission's `nonAscii` rule;
- an unsupported manifest pin, refused at the pin.

`scripts/checks/compiler/frontend_fuzz.lean` is a seeded, bounded, Lean-only fuzz campaign in the
`gates` shard of `tests.sh`, compiled in its own workspace (`frontend_fuzz.toml`), since Lean's
interpreter stops at its recursion limit below the nesting depths it runs. Its corpus grows when an
input reaches a new feature. Two kinds count. The first is what the linked `concrete` executable
reports: the exit status, diagnostic code, cited rule and location of a refusal, read from its
stderr, and how each image of an acceptance ended. The second is the front end's decisions in Lean:
token-kind pairs, each refusal rule with the token kind at its location, and outcome classes. The
run counts the additions a linked-executable feature decided alone, with no new front-end feature.
The executable's instruction coverage
is not observable without compile-time instrumentation of its C and a runtime to collect the
counters, which a Lean-only campaign cannot add. The campaign makes these comparisons on both routes:

- the registered front end against the kernel-evaluable one;
- the compiler's Memory observation against the source semantics, exactly;
- the independent byte-to-verdict reference (`IndependentSpec.Slice0.run` against
  `Compare.existing`, by rule, offset and trap site, explained only by the recorded findings or
  the over-limit class, which now requires `WithinLimit@1` at the digit the independent lexical
  reading predicts, with a control one byte off);
- path admission against the specification's independent path rules.

The linked executable runs on every refused input and every refused path, and on accepted inputs
within a quota for each category (the prefix's sources, its manifests, the seeded tail), so no
category starves another. A refusal must match the rendered diagnostic exactly. On an acceptance,
both images must end with the specification's observation. On Linux, processes run under the
exhaustive harness's `/proc` runner. Elsewhere, including the macOS gates shard, they run under a
portable Lean runner (`setsid`, `tryWait`, a group kill at the deadline). There, an image status of
128 or more cannot be told from a death by signal (Lean 4.35 folds the raw wait status and macOS
has no `/proc`), so it is never counted as matching: it is counted as unverified, and the Linux
shard verifies it. Stopping the group of a child already reaped is not an error (`ESRCH`), and a
child ending at the deadline gets the same drain window as a killed one. Runner controls check the
portable runner's deadline, that a real death by `SIGABRT` is left unverified against an expected
exit 134, and that an already reaped child's group can be stopped, on every platform; on Linux they
check that the harness runner reports that death as signal 6 and that both runners agree on a
refused build. `--portable` runs the whole native leg under the portable runner on Linux too.

Size cases at nesting depths up to 200,000 and a one-MiB comment always run. Each case has an
outcome computed from its construction alone, which both Lean legs must give. Valid forms exit 1
or 42. A dropped `)` is refused under `Parsed@1` at the `;` after the last `)`, byte 25 + 2·depth,
not at the last byte. A trailing `;` is refused at that `;`, the last byte. The linked executable
must give the CLI's verdict exactly (`cliRefusal`): the nesting depths past `Driver.nestingLimit`
are refused before the parser runs (`Driver.sourceLimitRefusal`, `WithinLimit@1`), and a depth of
1,000,000 runs on the executable alone, checked against that source-limit refusal.

The independent reference runs on files up to 16 KiB, and the Lean legs run the unchecked route
on files up to 1,024 bytes. The second bound comes from a finding. On that route, the lowering
past the front end takes time superlinear in the number of additions, and the SSA work limit does
not bound it: 240 additions took 18–21 s across runs and 481 took 356 s, against 0.5 s on the
checked route. Each run records that case.

A per-case deadline covers the native processes, and a hang is a check failure. Options that would
wrap are refused. The planted acceptance of two-, three- and four-byte overlong UTF-8 is checked
on fixed, otherwise valid inputs: the original refusal's rule and start offset, then acceptance
under the plant. It
is a test, not a proof.

The trust report (R-0763) states `Concrete.Driver.bytes_refines` as its end theorem
(`ConcreteChecks.TrustReport.endTheorem`), with the composed theorem it restates from the loaded
source (`registered_refines`, the root of the chain whose byte root it is) and that theorem's image
step and open premises. The gate fails if the end theorem is the byte root of no composed theorem's
chain. The report's claims include each chain's byte root (`ChainEntry.bytes`). The front-end
fuzzing is listed as a test run on every landing in the `gates` shards, and the gap "the bytes the
CLI reads" is removed: the reads themselves are `P_lean_runtime`'s, which the report prints in full.
Both files were regenerated with `scripts/checks/compiler/trust_report.lean`.
