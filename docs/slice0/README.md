# Concrete Slice 0

This draft describes the current checkout and the planned day-one release.
Release claims are pending qualification on the integrated revision.

## Build and run

The day-one targets are x86_64 Linux, AArch64 Linux and Apple Silicon macOS.
Installation is through Nix. The release will pin clang, the linker, the sysroot,
startup objects and libraries. Linux executables will link statically against
pinned musl.

<!-- TODO-GENERATED: Release Nix install and signature/provenance verification commands from the signed release manifest. -->

To try the current checkout from its root, build the CLI in the Nix development
shell. Use a fresh output path for each example.

```sh
nix develop
lake build concrete
.lake/build/bin/concrete build tests/slice0/answer.con -o build/answer --backend llvm
./build/answer/llvm.exe
echo "$?"
.lake/build/bin/concrete build tests/slice0/bindings.con -o build/bindings --backend lcb
./build/bindings/lcb.exe
echo "$?"
```

Each program exits with status 42 and prints nothing. The source path must be a
canonical project-relative `.con` path. Omit `--backend` to build both backends.

## Verify a build

```sh
.lake/build/bin/concrete build tests/slice0/answer.con -o build/answer
.lake/build/bin/concrete verify build/answer tests/slice0/answer.con
```

For each backend, `concrete build` writes a receipt (`llvm.receipt`, `lcb.receipt`)
and its certificate (`llvm.certificate`, `lcb.certificate`) beside the executable.
They are written in the same transaction as the executable: if any part fails,
nothing is published. The receipt records digests of the exact source bytes and
path, the project manifest, the route, the backend, the target, the profile and
the native plan's tool pins, the carriers the compiler produced, the published
files and the executable.

`concrete verify OUTPUT-DIRECTORY SOURCE.con` replays a publication offline.
Run it from the project root, in the development shell, with the `concrete`
executable that built the directory: the receipt records that executable's
digest, and the target and tool policy come from the shell. The directory must
hold exactly the files `concrete build` publishes for the backends whose
receipts it holds. For each such backend, the command reads the published files
and has the Lean kernel check the declaration
`Concrete.Native.Verify.lcb p = true` (or `Concrete.Native.Verify.llvm p = true`).
Here `p` is what it read, given to the kernel as literals. The kernel evaluates
the term itself: it reruns the registered compiler on the source and hashes the
published files. It takes no result from the compiled executable, except the
digests of the native objects, link inputs and executable.

When the kernel accepts, the command prints the declaration it checked, its time
and heartbeats, and the budget, and exits 0. An accepted LCB declaration
establishes `Concrete.Native.Verify.lcb_check`, `lcb_reads` and `lcb_carriers`:

* `lcb_check`: the source loads at its path, and the replay term
  `Concrete.Evidence.Replay.check` holds of the inputs the read determines.
  That is, the receipt decodes within the record limits, and its claim is the
  registered claim of Slice 0's checked LCB route. Rerun on the source at the
  verifier's target, the registered compiler gives carriers with the recorded
  digests. The published `lcb_body.s` and `lcb_rt.s`, the native objects, link
  inputs and executable have the recorded digests. On the verified path, the body
  is the kernel's own assembly. The profile is the production profile, with one
  tool pin for each handoff role of the plan, in order. So
  `Concrete.Evidence.Replay.sound` applies to the receipt.
* `lcb_reads`: every LCB build whose body and runtime assembly are the files read,
  and whose objects and image have the verifier's digests, is a build the
  verifier read (`Replay.ReadsBuild`).
* `lcb_carriers`: the published `lcb_rt.ssa` has the digest of the run's runtime
  input, and `lcb.certificate` is the record file of the receipt's certificate.

The LLVM declaration gives the same three with `Replay.checkLLVM`
(`llvm_check`, `llvm_reads`, `llvm_carriers`). There, the published
`component.ll` and `launcher.ll` have the digests of the modules the run renders.

What it rests on:

* The files the kernel is given are the published files: file reading
  (`P_lean_runtime`) and the encoding of bytes into literals (`P_lean_compiler`).
* The native object, link-input and executable digests are computed by compiled
  hashing (`P_lean_runtime` and `P_lean_compiler`). The kernel hashes about 270
  bytes a second, so it does not hash these files.
* The replay environment's digests identify the library whose kernel checks the
  term (`P_replay_identity`).
* `Replay.sound` keeps two hypotheses. The tool pins must resolve to the pinned
  binaries (`ToolPinsMatch`, through `PreLinkToolsMatch` on LCB), and the
  executable note must be placed in the image (`NotePlaced`). Both are premises
  of the native handoff.
* `lcb_rt.s`, and the body on the compatibility path (both Linux targets), are
  hashed, not re-derived.

A refusal exits 1 and writes
`verify refused: <backend>: the kernel refused Concrete.Native.Verify.<backend> = true: <reason>`.
The reason is the first failing check, named by a compiled evaluation of the same
checks in the same order; the verdict is the kernel's. A directory that is not the
published inventory is refused before the kernel runs. A run that cannot read a
file, cannot import the compiler's environment, or exceeds the kernel budget is
incomplete: it exits 2.

On `tests/slice0/answer.con` on x86_64 Linux, the LLVM declaration takes about
40 s and the LCB declaration about 60 s. The process peaks at about 9 GB. The
budget is 1,200,000,000 heartbeats for each declaration, about four times the
larger cost measured. `concrete verify` supports checked-route publications. It
needs the compiler's `.olean` files, so it runs from a development checkout; the
installed package's `concrete` has no `verify` command.

## Language and project file

A program is a single `fn main() -> u8` with zero or more immutable
`let name: u8 = expr;` bindings followed by one `return expr;`. Expressions
use unsuffixed decimal literals from 0 to 255, reads of previously bound
locals, parentheses and left-associative checked `+`. Operands evaluate
left to right. A multi-digit decimal literal cannot start with zero.
Local names must be distinct, and every bound local must be used at least once.
Source uses UTF-8, ASCII identifiers subject to the reserved name rules,
space, tab, LF and CR whitespace, and `//` line comments. Raw NUL
(byte `0x00`) and the byte-order mark (U+FEFF) are forbidden anywhere in source.
See the [surface grammar](../../ConcreteSpec/Spec/Surface0.lean).

From [answer.con](../../tests/slice0/answer.con):

```con
fn main() -> u8 { return 20 + 22; }
```

From [bindings.con](../../tests/slice0/bindings.con):

```con
fn main() -> u8 {
    let self: u8 = 20;
    let as: u8 = 1;
    return (self + as) + (self + as);
}
```

The current checked build refuses [overflow.con](../../tests/slice0/overflow.con).
Backend limits can also cause a build refusal.

The project root may contain a UTF-8 TOML 1.0.0 file named `Concrete.toml`.
The manifest reader accepts up to 64 KiB and applies a syntax depth limit of
16 to key paths and nested values. Without a manifest, the driver uses
language rules 0.1 and the default SSA work limit. With it, the rules pin
is required and the work limit is optional.

```toml
language-rules-version = "0.1"

[budgets]
ssa-work-ticks = 64000000
```

In the current schema, `budgets` can also use TOML dotted keys or inline-table
syntax. The work limit is an integer from 1 through 9,223,372,036,854,775,807
and defaults to 64,000,000 ticks. Other keys and tables are refused.
See the [manifest schema](../../ConcreteSpec/Spec/Manifest.lean).

For closure, the approved schema adds `[policy] max-stack-bytes` as a
whole-program stack limit checked against the final linked binary. The planned
key accepts integer byte counts from 1 through 9,223,372,036,854,775,807
and defaults to 8 MiB. The current schema refuses the key.
See the [stack policy decision](../decisions.md#amendment-2026-12-06-stack-budget).

<!-- TODO-GENERATED: Release language pin, manifest keys and defaults from the integrated manifest schema and driver settings. Confirm stack policy support against the registered stack-policy result. -->
<!-- TODO-GENERATED: Release route and refusal examples from the registered driver, located diagnostics and tests/manifest.tsv after the reseal. -->

## Proof boundary

<!-- TODO-GENERATED: Replace the draft proof status with the claim table from the integrated chain registry used by concrete facts and offline replay. List theorem roots, endpoints and open premises per backend, route and target. -->

| Backend | Current proof status | Day-one endpoint |
| --- | --- | --- |
| LCB | The registered refinement theorem starts at parsed source and reaches `LCBInput`. | Declarative source spec to `LCBInput`. |
| LLVM | The registered emitter theorem uses `P_registered_print` (`P_print` at the exact output). Source-to-module composition is open. | Declarative source spec to the LLVM module pair (`component.ll` and `launcher.ll`), with its registered premises. |

No registered image claim binds a build's files to its native image on either
backend. On LCB, `Concrete.Slice0EndToEnd.registered_lcb_image` proves that the
linked image of every build whose handoff consumes the registered output exactly
(`Concrete.Premises.RegistryLCBHandoffs`) refines that output (the `LCBInput`
carrier, not the files `lcb_body.s` and `lcb_rt.ssa`) under the LCB premises
below. On LLVM, `Concrete.Chain.llvm_sourceImage` relates a source program's
observations, not its traces, to the modeled process of a build's linked image.
It takes as hypotheses source safety, the source-to-module behavioral
correspondence that no theorem proves yet (ISS-0156) and the LLVM premises below
at an `LLVMInput` carrier. It takes no build handoff, so it does not tie that
carrier or image to the files a build writes. No production native reference
instantiates the premises of either theorem.
The planned conditional claim applies to the exact linked `lcb.exe` or
`llvm.exe` bytes produced by the build for its target (x86_64 Linux, AArch64
Linux or Apple Silicon macOS), under the applicable named premises below.
Real machine code and OS execution remain outside the proved endpoints.
See the [current registered theorem coverage](../../Concrete/README.md#the-source-to-lcb-theorem).
Run `.lake/build/bin/concrete facts` for the current theorem coverage and premises.

Refusals are covered at the same driver entry. The specification's verdict
(`Driver.Refusals.Forbids`) is stated over specification relations, not over the registered
lexer, decoder or Core checker:

* the lexical relation `Surface0.Lexes`;
* the shared recognition grammar and the slice-0 grammar `Surface0.Derives`;
* the `Slice0Rules` judgments;
* surface preparation's translation, `SurfacePreparation.prepareSurface0`;
* the declarative Core typing judgment, through `Frontend.CoreRefusals.CoreFirst`.

`Driver.Refusals.refusal_sound` classifies every refusal of the production run on either route
as one of:

* the source is outside the slice-0 domain: its entry file is missing or it selects another
  slice;
* the specification forbids it under exactly the reported rule;
* the scanner's digit limit is exceeded (a resource limit, not a language rule), with the measured
  digit run, the literal valid through its first digit past the limit, and that digit's span as
  the reported span;
* a backend stage refuses a program the front end accepts, with a failure that reports no
  source cause, as a resource limit, backend policy or a validator refusal.

For a source in the domain, every lexical refusal other than the digit limit, and every parser,
surface and Core-checker refusal, falls in the second class.

On a fixed route, the specification forbids a source under at most one rule
(`Driver.Refusals.forbids_unique`): at most one rule per route. The two routes can differ. A
control in `ConcreteChecks/StageInterfaces/RefusalSpec.lean` shows that
`fn main() -> u8 { let x: u8 = 200 + 56; return 42; }` is refused and forbidden under
`AdditionFits@1` alone on the checked route, and under `LocalsUsed@1` alone on the unchecked route,
which checks the sum at run time. Stage order decides first. Within a stage, the deciding
violation is:

* at the parser stage, a token stream with no complete derivation in any slice is refused under
  `Parsed@1`; for a stream with a complete derivation, the first out-of-slice event of that
  derivation, in source order, decides;
* at surface preparation, the first violation in source order, of which the rule is identified;
* in Core checking, the first statement without a typing derivation, then the return.

`Driver.Refusals.refusal_complete` shows that a forbidden source is refused under exactly its
rule, unless the run stops first at the scanner's digit limit. This covers:

* the lexical rule `Lexed@2`;
* the parser rules `Parsed@1`, `AdmittedProduction@3` and `DecimalLiteral@1`;
* the surface rules `EntryName@1`, `FreshLocal@1`, `UnreservedLocal@2`, `LocalBound@1`,
  `ExpectedTypeLiteral@1`, `ReachableBody@1` and `Returns@1`;
* the Core rules `LiteralTyped@1`, `AdditionFits@1` (checked route) and `LocalsUsed@1`.

The theorems fix the rule. They fix the primary span only for `AdmittedProduction@3` and
`DecimalLiteral@1`, as the span of the first out-of-slice event
(`Driver.Refusals.unsupported_refusal_primary`). Manifest refusals precede the driver entry and
are not covered. `NamedBinding@1` is not counted: the slice-0 grammar has no wildcard binding.
The [module header](../../Concrete/Driver/Refusals.lean) lists the open links.

CI independently re-checks all theorems of `ConcreteSpec`,
`ConcreteSpecEvidence` and `Concrete` with con-leche in verified mode and
nanoda. The [re-check](../../scripts/proofs/external.sh) includes every
theorem's transitive declaration dependencies and verifies that the exported
declarations match Lean's environment.

<!-- TODO-GENERATED: Report proof replay, native conformance and stack-policy results separately from the integrated claim registry, replay checks and release qualification. -->

## Assumptions

<!-- TODO-GENERATED: Replace this draft summary with exact premise IDs, scope and owners from the integrated claim registry and Concrete/PremiseCatalog.lean, including publication, real OS fidelity and macOS premises. -->

- For native LLVM, `P_registered_print` applies `P_print` to the exact output.
  `P_llvm_module_wf`, `P_llvm_module_semantics` and `P_toolchain[llvm]`
  cover module well-formedness, interpretation and object compilation.
- For native LCB, `P_lcb_compatibility` covers Linux and `P_lcb_native`
  covers the macOS route. Runtime lowering and assembly have separate premises
  (`P_lcb_runtime_lowering` and `P_assembler`).
- Both backends use `P_link_inputs`, `P_linker`, `P_image_decode`, `P_loader`
  and `P_isa` for link inputs, linking, exact image decoding and execution in
  the decoded model, loading and machine-model fidelity. `P_rt` covers
  runtime entry and `P_trap_site` covers trap rendering on stderr.
- `P_launch`, `P_image_stack` and `P_live` cover launch admission, stack
  availability and scheduling, and a fourth environment premise covers stderr and exit.
  The launch premise is `Arm64Run.StderrReady` (catalog id `P_stderr_exit`), stated only in its documentation.
  Real OS fidelity remains an open assumption. On macOS, the release must name
  `dyld` and `libSystem` fidelity explicitly.
- `P_build_orchestration` binds the driver's actual invocations and retained
  inputs to the build handoffs: the Lean runner records the native invocations
  and bytes, and accepted traces establish the exact handoffs.
  `P_digest_binding` covers collision resistance for replay digests and
  published artifact inventories.
- The distributed tool relies on `P_lean_kernel`, `P_lean_compiler` and
  `P_lean_runtime`. The [premise catalog](../../Concrete/PremiseCatalog.lean)
  records the current identities and their scope.
- The CLI stages output in a fresh sibling directory, checks its inventory, flushes
  the receipt and publishes by one rename to an absent destination. It refuses any
  existing destination. The exact inventory guarantee assumes both
  `P_output_directory_exclusive` and complete successful directory enumeration under
  `P_lean_runtime`. Lean 4.35's POSIX `readDir` accepts a null `readdir` result as
  the end of the listing without checking for an enumeration error. Its pure Lean
  filesystem API supplies no separate completeness check. Publication provides no
  power-loss durability guarantee.
  [Lean 4.35 runtime source](https://github.com/leanprover/lean4/blob/v4.35.0/src/runtime/io.cpp#L1076-L1097)

## Unsupported

Windows, Intel macOS, freestanding targets and non-Nix installation are outside
the day-one scope. Language features outside the subset above are unsupported,
including other types and arithmetic, mutable bindings, branches, loops,
function calls, modules, borrowing and I/O. The current LCB proof provides no
guarantee about runtime resource exhaustion.
