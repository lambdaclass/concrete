# Concrete Slice 0

**Draft.** This page describes the current checkout. No signed release of slice 0 exists yet. What is
missing here depends on that release and is listed in one place: [Waits for the signed
release](#waits-for-the-signed-release).

## Build and run

The day-one targets are x86_64 Linux, AArch64 Linux and Apple Silicon macOS.
Installation is through Nix, which pins clang, the linker, the sysroot, startup
objects and libraries. The [package page](../../nix/README.md) has the commands that install
the current checkout. Linux executables are static. On AArch64 Linux they link no libc: they start
at Concrete's own `_start` and make only `write` and `exit_group` system calls. On x86_64 Linux they
link pinned musl. On macOS they link the system library, `libSystem`, dynamically.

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

Each built program exits with status 42 and prints nothing; `concrete build` itself
prints `language-rules version 0.1`. The source path must be a
canonical project-relative `.con` path. Omit `--backend` to build both backends.

## Verify a build

```sh
.lake/build/bin/concrete build tests/slice0/answer.con -o build/answer-both
.lake/build/bin/concrete verify --compiled build/answer-both tests/slice0/answer.con
.lake/build/bin/concrete verify build/answer-both tests/slice0/answer.con
```

**What a build carries, and what the two commands add**
([owner, 2026-12-30](../decisions.md#decided-2026-12-30-kernel-replay-release-audit)):

| | who evaluates the checks | also rests on | cost for this program | verdict starts |
|---|---|---|---|---|
| `concrete build`: every published build | compiled code, when it writes the receipts | the Lean compiler | part of the build | (none: the receipts record it) |
| `concrete verify --compiled`: the routine check | compiled code, again, on the published files | the Lean compiler | seconds | `checked … in compiled code, not by the Lean kernel` |
| `concrete verify`: the audit every release needs | the Lean kernel | the Lean kernel | minutes, about 10 GB | `verified …: the kernel checked` |

The two commands evaluate the same terms on the same bytes, and the theorems about those terms do not depend on
who does. A build is kernel-checked only once the audit accepts that exact publication; until then it is
compiler-checked, and no published file says otherwise. Even in the audit, compiled code reads and hashes
files and reproduces the publication ([what it rests on](#verify-a-build), below).

The output path is a new one: `concrete build` never replaces a published directory, and refuses an
existing path with exit status 2.

For each backend, `concrete build` writes a receipt (`llvm.receipt`, `lcb.receipt`)
and its pre-link certificate (`llvm.certificate`, `lcb.certificate`) beside the executable.
They are written in the same transaction as the executable: if any part fails,
nothing is published. The receipt records digests of the exact source bytes and
path, the project manifest, the route, the backend, the target, the profile and
the native plan's tool pins, the carriers the compiler produced, the published
assembly or modules, the native objects, the link inputs and the executable.
The trace, the link inventory, `runtime-premises.txt`, the image certificate and the
image-validated receipt have no digest in the receipt: `concrete verify` compares them with its reproduction.

The image certificate (`<backend>.cert`) is another file than the pre-link certificate
(`<backend>.certificate`). On aarch64
Linux, `concrete build` writes `<backend>.cert`, the final-image checker's certificate
of the executable, or `<backend>.cert-refused`, a note of the reason there is none; on
other targets it always writes the note. `concrete verify-image SOURCE.con IMAGE
CERTIFICATE INVENTORY` checks one image against its certificate, without the receipt;
`INVENTORY` is the build's `<backend>.link.sha256`. It runs the compiled verifier, and
the development CLI then has the Lean kernel check an LCB image, by the theorem
`concrete verify` checks (below), or with `--compiled` evaluates the same term in compiled code. It does not depend on which executable published the
image, so it is how the kernel checks an image the installed compiler published, which
`concrete verify` refuses because its receipt records another executable. Run it from
the project root, in a development checkout. The installed CLI's `verify-image` and
every LLVM image get the compiled verdict only, which says that no kernel checked the image.

For the LCB image, `concrete build` also writes `lcb.image-receipt`, the image-validated
receipt that rests on `lcb.cert`, or `lcb.image-receipt-refused`, a note of the reason
there is none. A build with the note has only the conditional claim of `lcb.receipt`. The
image-validated receipt is a separate file because every build has `lcb.receipt`, which
`concrete verify`'s kernel check replays, and only an accepted image has this one. An
LLVM image has no image-validated receipt: every claim about it is conditional on its named
premises, and it is not independently checked.

`concrete verify OUTPUT-DIRECTORY SOURCE.con` replays a publication offline. The description that follows is
of the audit. With `--compiled` the command makes the same reads and the same reproduction, hashes its library
in place, and evaluates the terms of layers 1 and 3 in compiled code; a refusal then says `compiled code refused`
where the audit's says `the kernel refused`, and no budget applies.

Run it from the project root, in the development shell, with the `concrete`
executable that built the directory. The receipt records that executable's
digest and the digest of the compiler library it imports. The target and tool
policy come from the shell.

The command selects the source's build itself. The directory must hold exactly
the files `concrete build` publishes for the backends whose receipts it holds.
It reads each file once, within a bound:

* an evidence receipt (`<backend>.receipt`), an image-validated receipt (`lcb.image-receipt`) or a
  pre-link certificate (`<backend>.certificate`) longer than the record limits is refused;
* a text file over 1 MiB (an image's detached certificate, `<backend>.cert`, is one), or an object or executable over 1 GiB, leaves the run
  incomplete.

It then copies and identifies its library. It reads each file the Lean
importer can read for the modules it imports (`.olean`, `.olean.server`,
`.olean.private`, `.ir.sig`, `.ir`) once, hashes those bytes and writes them into
a fresh directory only its user can open, and imports from that copy alone. The
library identity is its executable's digest and the digest of the manifest of
those files, each with its SHA-256. Once a library file has been read, replacing
it changes neither the identity nor what the kernel imports, since both come
from the bytes read. A file replaced before the command reads it is read in its
new state, and both reflect that state. It finds the
library from its own build tree, ignoring `LEAN_PATH`. For each backend, in two
layers, and for an LCB image with an image-validated receipt in a third; the verdict is the
conjunction of them all:

1. **The kernel.** It has the Lean kernel check the declaration
   `Concrete.Native.Verify.lcb p = true` (or
   `Concrete.Native.Verify.llvm p = true`), where `p` is what it read, given to
   the kernel as literals. The kernel evaluates the term itself. It reruns the
   registered compiler on the source and hashes the source, the manifest, and
   the assembly or modules. It decodes the receipt within the record limits,
   hashes the canonical encoding of the certificate inside it and compares that
   digest with the receipt's. It compares the published certificate file byte
   for byte with the record-file encoding of that certificate. It hashes
   neither the receipt nor the certificate file. It compares the receipt's
   build identity with the library identity. It is not given the trace, the
   link inventory, `runtime-premises.txt`, the image certificate or the image-validated receipt. From the compiled executable it
   takes only the files' bytes, the digests of the native objects, link inputs
   and executable, and the library identity.
2. **The reproduction.** It reruns the build's own plan over the files it read,
   under the loaded, digest-checked tool policy, without starting a process or
   writing a file. It requires every file the build would derive to be the
   published one:
   * the body assembly and the runtime input;
   * `lcb_rt.s`, lowered in process;
   * the trace, which the plan's checker must accept;
   * `<backend>.link.sha256` and `<backend>.trace`;
   * `runtime-premises.txt`;
   * the receipt's tool pins: role, invocation and the policy tool's digest;
   * the receipt and certificate bytes;
   * the image's detached certificate (`<backend>.cert`) or the note of why it has none
     (`<backend>.cert-refused`);
   * on LCB, the image-validated receipt (`lcb.image-receipt`) or the note of why it has none
     (`lcb.image-receipt-refused`);
   * the image's stack fact (`<backend>.stack-fact`), and that the project's stack limit admits the
     image.

   This layer is compiled code (`Concrete.Native.Reproduce`), so it rests on
   the catalog's Lean-compiler premise.
3. **The kernel, on the image.** When the publication holds `lcb.image-receipt`
   (aarch64 Linux), it has the Lean kernel check
   `Concrete.Native.Verify.lcbImage p = true`, where `p` is the published
   `lcb.exe`, `lcb.cert` and `lcb.link.sha256`, the source, its path, the
   manifest, the route and the target, as literals. The kernel computes the
   certificate the image's bytes determine, checks the image with it, compares
   its text with the published file, requires the image's code to show the LCB
   backend, reruns the registered compiler and checks the image against its
   output. `lcbImage_sound` states what follows: the source program corresponds
   with that image, whose code shows the LCB backend. Its cost is given below. The kernel
   does not read `lcb.image-receipt`, which layer 2 compares. That receipt was
   written by compiled code, so it records the image as compiler-checked; the
   kernel's verdict is the command's own, not the receipt's.

When every backend passes every layer, the command prints one line per backend
and exits 0. Each line gives the declaration the kernel checked, its time and
heartbeats, and the budget; the LCB line then says the same of the image, or
that `lcb.exe` has no image-validated receipt and the kernel checked no claim
of it. An accepted LCB declaration establishes
`Concrete.Native.Verify.lcb_check`, `lcb_reads` and `lcb_carriers`:

* `lcb_check`: the source loads at its path, and the replay term
  `Concrete.Evidence.Replay.check` holds of the inputs the read determines.
  That is, the receipt decodes within the record limits, and its claim is the
  registered claim of Slice 0's checked LCB route. Rerun on the source at the
  verifier's target, the registered compiler gives carriers with the recorded
  digests. The published `lcb_body.s` and `lcb_rt.s`, the native objects, link
  inputs and executable have the recorded digests. On the verified path
  (`aarch64-darwin`), the body is the kernel's own assembly. The profile is the
  production profile, with one tool pin for each handoff role of the plan, in
  order. So `Concrete.Evidence.Replay.sound` applies to the receipt.
* `lcb_reads`: every LCB build whose body and runtime assembly are the files read,
  and whose objects and image have the verifier's digests, is a build the
  verifier read (`Replay.ReadsBuild`).
* `lcb_carriers`: the published `lcb_rt.ssa` and the run's runtime input have
  one digest, and `lcb.certificate` is the record file of the receipt's
  certificate.

The LLVM declaration gives the same three with `Replay.checkLLVM`
(`llvm_check`, `llvm_reads`, `llvm_carriers`). There, the published
`component.ll` and `launcher.ll` have the digests of the modules the run renders.
The reproduction establishes `Concrete.Native.Reproduce.check_sound` and
`checkImageRecords_sound`. On LCB it
also establishes `lcb_body` (the published `lcb_body.s` is the selected output's
assembly) and `lcb_lowered` (the published `lcb_rt.s` is the pinned backend's
lowering of its runtime input).

What it rests on:

* The files the kernel is given are the published files. This rests on file
  reading (the catalog's Lean-runtime premise) and on the encoding of bytes into
  literals (its Lean-compiler premise).
* The native object, link-input and executable digests are computed by compiled
  hashing (the Lean-runtime and Lean-compiler premises). The kernel hashes about 270
  bytes a second, so it does not hash these files.
* The library identity is computed by compiled hashing. That it identifies the
  library whose kernel checks the term is the replay-identity premise. A library rebuilt
  without relinking the executable, or an executable rebuilt from other
  sources, records different digests and is refused.
* `lcb_rt.s` and the body on the compatibility path (both Linux targets) are
  hashed by the kernel and re-derived by the compiled reproduction, not by the
  kernel. The pinned LCB backend keeps its state in `Std.HashMap`, which the
  kernel does not reduce.
* `Replay.sound` keeps two hypotheses, both premises of the native handoff. The
  tool pins must resolve to the pinned binaries (`ToolPinsMatch`, through
  `PreLinkToolsMatch` on LCB). The executable note must be placed in the image
  (`NotePlaced`). The reproduction checks the pins against the loaded policy,
  but not that the tools produced the published objects.

A refusal exits 1 and writes one line, `verify refused: <reason>`, and nothing
on stdout:

* a kernel refusal reads
  `<backend>: the kernel refused Concrete.Native.Verify.<backend> = true: <check>`;
  the check is named by a compiled evaluation run after the refusal, and the
  verdict is the kernel's. A refused image reads
  `lcb.exe: the kernel refused Concrete.Native.Verify.<piece> = true: <check>`;
* a reproduction refusal names the first published file that differs;
* a directory that is not the published inventory is refused before any
  layer runs.

A directory that holds no receipt is refused first. After that, a source or
`Concrete.toml` that `concrete build` refuses is refused before those checks, with the line and exit status `concrete build` gives it (a cited place is
named `path:line:col`, below).

A run is incomplete, and exits 2, when it cannot read a file, a text file, object or
executable exceeds its bound, it cannot import the compiler's environment, or the kernel
exceeds its budget. An evidence receipt, an image-validated receipt or a pre-link certificate
longer than the record limits is refused instead, and exits 1 (above).

Measured on `tests/slice0/answer.con` on an x86_64 Linux server that was running other jobs
(2026-12-17, compiler at commit `361b55c79`):

* the LLVM declaration took 30 s, and the LCB declaration 43 s;
* the whole command took 1 min 23 s for both backends, and the process peaked at 10.1 GB;
* `concrete build` of both backends took 8 s and peaked at 0.5 GB.

An x86_64 Linux build has no image-validated receipt, so those figures include no image check. The
kernel's check of an AArch64 Linux `lcb.exe`:

* 41 s and 3.7 GB for `answer.con`, and 56 s and 3.8 GB for `bindings.con`, each alone in a process on
  an x86_64 Linux server (2026-12-16, [module header](../../Concrete/Native/LcbImageCommand.lean));
* 54 s in `concrete verify-image`, and 58 s inside `concrete verify` of both backends, on a GitHub
  `ubuntu-24.04-arm` runner, for `return 42;` (CI run 50029506107, at the same commit). In that
  `concrete verify` the LLVM declaration took 39 s and the LCB declaration 52 s. The run records no
  memory figure and no time for either whole command.

The check of an AArch64 Linux image grows faster than the image, and it does not finish for every program
that `concrete build` accepts. Measured on accepted programs that only add numbers (2026-12-17, the same
x86_64 server, image check alone):

* 12 additions: about 3 minutes and 10 GiB;
* 24 additions, each bound by its own `let`: 7 min 30 s and 22 GiB;
* 32 additions in one expression: 11 min 23 s and 33 GiB;
* 32 additions, each bound by its own `let`: not decided. The check stopped at its budget.

For a program of about that size or larger, expect `concrete verify` to be incomplete (exit 2) or to run
out of memory. An undecided check never counts as a pass (ISS-0201): such a build stays compiler-checked.
`concrete verify --compiled` accepts the last program, for AArch64 Linux, in 33 s on an x86_64 Linux server
(2026-12-30), 23 s being the time its `concrete build` took.

CI runs `concrete verify --compiled` on every landing, and `concrete verify` every night and for every release,
on both Linux targets and not on macOS, whose runner has less memory than the audit needs.

The budget is 1,200,000,000 heartbeats for each declaration, about four times the
larger cost measured for the two declarations of a build. `concrete verify` supports checked-route
publications. It needs the compiler's `.olean` files, so it runs from a development checkout. The
installed package's `concrete` has no `verify` command (it has `build`, `verify-image`, `facts`,
`check-native-policy`, `help` and `--version`), and records its executable's digest for both identity
digests.

The trusted CLI is the installed one, the Nix package's `concrete`
(`nix/PackageMain.lean`). On Linux it is a static PIE with no program
interpreter, so the dynamic loader's `LD_PRELOAD` does not apply to it, and it
loads its native tool policy from its own installation against the SHA-256
compiled into it (`PolicyAnchor.lean`). It reads no environment variable to
choose a policy, a target or a tool.

`.lake/build/bin/concrete` (`Main.lean`) is the development CLI. It trusts its
environment, which the Nix development shell sets up:

- `CONCRETE_NATIVE_TARGET` selects the native target;
- `CONCRETE_NATIVE_POLICY` names the native tool policy. It must be the
  `tool-policy.json` of a Nix store object, and the CLI loads it, by the same
  function as the installed CLI, against the digest that the store object's
  `PolicyAnchor.lean` records. The environment chooses the store object, so
  this check binds the policy to its generator's record but adds no trust root;
- it is a dynamically linked executable, so the dynamic loader and its
  environment (`LD_PRELOAD`, `LD_LIBRARY_PATH`) run code inside it;
- the Lean toolchain and the libraries the development shell provides.

Neither CLI has a publication barrier or reads any other `CONCRETE_*`
variable.

### A clean-host run (2026-12-20)

The commands of [Build and run](#build-and-run) and [Verify a build](#verify-a-build), then the
package page's `nix build .#concrete`, were followed at
`a42ae717f830cf0bba4d5ce7de81040f71b8023d` (tree `76cd25812f4e6b39c54de6f375c8636808bdb9cd`) on
`concrete-ci-2` (x86_64 Linux, 30 cores), in a fresh clone with a fresh `HOME`. The development shell
gave Lean 4.35.0 and clang 21.1.8. Every step exited 0.

Cache context. The Nix store was already populated by earlier work on that host, so this is not a cold
Nix store: the development shell started in 1.3 s, and `nix build` fetched 66 store paths from
`cache.nixos.org` and built 4 derivations, `concrete-0.1.0` among them. Lake had no cache: `lake build
concrete` fetched `lean-compiler-backend` from GitHub and ran 721 jobs (359 Lean modules, 359 C
objects and the executable, 719 of them printed as built and none replayed). Two jobs of main's CI run 50605023577 ran on the
same host during the run (Root checks until 09:04:39Z, Lean build until 09:16:33Z); the run itself took
from 09:04:13Z to 09:13:12Z.

Each step was timed with GNU `time -v`. Peak memory is the largest resident set of any process the
step waited for. `nix build` runs its builds in the Nix daemon, outside that process tree, so its figure
is the client's alone.

| Step | Wall time | Peak memory | Result |
|---|---|---|---|
| `git clone`, then check out the commit | 7.6 s | 447 MiB | the commit and tree above |
| `nix develop -c true` | 1.3 s | 420 MiB | |
| `lake build concrete` | 2 min 04 s | 1.99 GiB | 1,065 s of user time (904% CPU) |
| `concrete build tests/slice0/answer.con --backend llvm` | 9.6 s | 475 MiB | `language-rules version 0.1`; `llvm.exe` exits 42 |
| `concrete build tests/slice0/bindings.con --backend lcb` | 9.5 s | 475 MiB | `language-rules version 0.1`; `lcb.exe` exits 42 |
| `concrete build tests/slice0/answer.con` (both backends) | 10.2 s | 472 MiB | `language-rules version 0.1` |
| `concrete verify` of that directory | 1 min 33 s | 9.52 GiB | both backends verified (below) |
| `nix build .#concrete` | 4 min 38 s | 1.15 GiB (client) | the package |
| the package's `concrete help` | 0.04 s | 116 MiB | the usage line |
| the package's `concrete build tests/slice0/answer.con`, in the development shell | 5.2 s | 361 MiB | `language-rules version 0.1`; `llvm.exe` and `lcb.exe` exit 42 |

The programs the table says exit 42 ran in under 0.01 s each, with peaks of 5,656, 5,684 and 5,688 KiB for the three run steps (the last runs both of the package's programs); the two programs of the both-backends build were verified, not run. In `concrete verify`, the kernel checked
the LLVM declaration in 31,713 ms and 232,484,132 heartbeats, and the LCB declaration in 50,021 ms and
289,191,659 heartbeats, against a budget of 1,200,000,000 each; `lcb.exe` has no image-validated receipt
on x86_64 Linux, so the kernel checked no claim of the image.

Sizes, in bytes: the development CLI `.lake/build/bin/concrete` 129,467,016 and the package's
`concrete` 125,622,568; `llvm.exe` 8,160 and `lcb.exe` 8,288 for `answer.con` (the same from either
CLI), and `lcb.exe` 8,384 for `bindings.con`.

This run does not cover:

* the AArch64 Linux and Apple Silicon macOS hosts;
* the unchecked route: no option of `concrete build` selects it ([Refused programs](#refused-programs));
* SSA ticks: no output of `concrete build` or `concrete verify`, and no published file, reports the SSA work
  a build spends. The receipt records the work limit, not the work, and the only message that names a tick
  is the `BACKEND-LIMIT` refusal, whose attempted tick is the limit plus one;
* CI step times, which are in the CI runs and not measured here.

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

The work limit meters one check: the SSA renaming check that the registered SSA
producer runs on the Memory program and the SSA program it built from it
(`Memory.SSARenamingCheck.checkProducerRenaming`, run from the limit in
[Program.lean](../../Concrete/Memory/SSARenamingCheck/Program.lean), called by
`Memory.ReferenceSSA.buildSSAImage`). Each backend's build runs it from the full limit,
which each backend's profile carries (`Driver.productionProfile`). A tick is one unit of
that check's work. The check is `Memory.SSARenamingCheck.producerCheck`, a value of the work
monad `CheckM` ([Work.lean](../../Concrete/Memory/SSARenamingCheck/Work.lean)), and
`checkProducerRenaming` runs it once from `Profile.maxSSAWork` (`Program.lean:237`). The exact
definition of the work a program needs is that check's: `CheckM.needs` (`Work.lean:78`) states
that it needs a definite number of units, stops under the work rule at every smaller budget, and
from there on gives one result whatever the budget.

Every unit drawn from the limit is spent by one of two charging primitives, both in Work.lean:
`tick` (`Work.lean:165`), one unit, and `chargeCount` (`Work.lean:222`), a given number of units
at once. `CheckM`'s constructor is private to Work.lean, and every `CheckM` built there runs
only the steps of `tick`, `chargeCount` and of the checks passed to it. The SSA metering audit
(`scripts/checks/compiler/ssa_metering.lean`) covers the dependency closure of its configured
production roots (`productionRoots` in that file), not every module. Within that closure and outside
Work.lean it reports any use of the constructor, its field or its eliminators, and accepts
`CheckM.run` only at each budget wrapper's pinned run. Code outside the closure, such as the test
fixtures in `ConcreteChecks`, may call `CheckM.run` elsewhere. Every other charge is built from
these two; for example `chargeNat` (`Work.lean:261`) is one `chargeCount` of a natural number's
binary length `Nat.log2 n + 1`. A charge is paid whole or not at all: `tick` needs one unit, and
`chargeCount` refuses a charge larger than what is left, even when some budget remains.

The check's main kinds of charge include:

- One unit at each step of its walk over the two programs: before each obligation it tests
  (`require`, `requireSome`), each list or array element it walks (`requireEach`, `eachRow`,
  `chargeRows` and Work.lean's metered list operations, such as `meteredMap`, `meteredFilter`
  and `meteredGet`), each Memory instruction it renames (`Segment.lean:539`), and each
  function, block, terminator, edge, worklist node, binding update and origin it visits.
- Each structural comparison (`meteredEq`, `Work.lean:358`; `meteredDisjoint`,
  `Work.lean:406`): one unit, then a reservation for each operand (`EqualityWork.charge`). That
  reservation is one unit per list row, one `chargeNat` per natural number (the numbers of
  places, blocks and values, operation checks' discriminators, path ordinals, occurrence
  indices, and an origin's operation and each field of its source span), and one charge per
  name of its UTF-8 bytes. Scalar types, Booleans and bytes add nothing to the comparison's
  unit.
- Operand reservations made directly inside metered predicates and plans, without a
  comparison's unit: the incoming-edge analysis (`Incoming.lean:257`, `:276`, `:584`), the
  static check's guard shapes (`SSAStaticCheck.lean:284`, `:310-311`) and the binding events
  (`chargeBindingEvent`, `BindingWork.lean:224-230`).
- Each identifier increment (`meteredSucc`, `Work.lean:694-698`): one `chargeNat` of the
  identifier before adding one. `meteredParams` (`Work.lean:700-707`) makes one per parameter
  it allocates, with one unit, for each block's parameters (`Program.lean:207`) and in the
  residual-add continuation (`Segment.lean:132-133`).
- Each name it reads (`meteredNameChars`): one charge of its UTF-8 bytes.
- Its key indices ([KeyIndex.lean](../../Concrete/Memory/SSARenamingCheck/KeyIndex.lean)):
  for each natural number it encodes as a key (`natKeyM`), one unit, then one charge of its
  32-bit word count `Nat.log2 n / 32 + 1`, then one charge of `2 * (Nat.log2 n + 1) + 2` if
  the number is below 2^32, or else one charge of `2 * words + 33` before encoding the rest
  of the number the same way; one unit per element of a list key and one for its end, per
  tag bit of an occurrence or sum key, and per row of a trie it builds. Building a key index
  first probes the table's size, one unit per row up to nine (`shortTable`,
  `KeyIndex.lean:586-595`). A table of up to eight rows stays a list, and a lookup in it is a
  linear search with one comparison per row it passes (`meteredLookup`,
  `KeyIndex.lean:623-631`). In a larger table, and in every key map, a lookup or insertion
  encodes the key and then charges one unit per trie node it visits (the key's bits plus one).
- Each row prefix it drops (`dropRows`): one charge of the number of rows dropped.
- Each binding fact read from the cached binding analysis (`reserveCached`, in
  [BindingWork.lean](../../Concrete/Memory/SSARenamingCheck/BindingWork.lean)): one unit per
  root, then one charge of the graph's block count and one of the fact's cached tally.

The [stage interface notes](../compiler/STAGE_INTERFACES.md) describe the same comparison and
key charges. The kernel-checked control `oversized_layout_uses_numeric_budget`
([WorkLimit.lean](../../ConcreteChecks/StageInterfaces/Memory/WorkLimit.lean)) puts the same
layout size in both headers of a registered producer pair and proves that the check spends
12,819 units when the size is 1 and 12,000 more when it is 2^6000, twice the growth of the
size's binary length from 1 to 6,001.

How many units the check needs depends only on the two programs, not on time or on how long
the built program runs. Nothing else draws on this limit: lexing, parsing, elaboration,
admission, the MIR and Memory lowerings, BIR building and emission, the producer's own
construction of the SSA program, and the checks it makes before the renaming check
(`checkVirtualRootsCopy`, the residual-check and lifetime preflights and `SSA.checkHandoff`)
run outside it, and the check does not compare or charge the project's source text. The front
end counts its own work separately (`WorkM`, [WorkLoop.lean](../../Concrete/WorkLoop.lean))
and compares that count with no limit. Its aggregate bound covers refusals only:
`Driver.RefusalWork.refusal_work` bounds the total charge of a run that the front end refuses,
linear in the project's bytes and number of files, with a logarithm more when the Core checker
refuses; `Driver.RefusalWork.frontEndWork` gives nothing when the front end accepts, so that
theorem bounds no accepted program's front-end work. The work the check leaves is handed to the registered
SSA passes, and slice 0 registers none.

The first charge the remaining budget cannot pay stops the check with no result, and `concrete build` refuses the
program under the resource rule `Profile.maxSSAWork` revision 1 with `BACKEND-LIMIT` and exit
status 2. The message names the backend, the attempted tick and the key, for example
``BACKEND-LIMIT: incomplete (LCB backend: SSA checking: attempted tick 64,000,001 exceeds `budgets.ssa-work-ticks` = 64,000,000 in `Concrete.toml`)``.
The attempted tick is always the limit plus one, not the work the program needs.

The schema also admits `[policy] max-stack-bytes`, a whole-program stack limit
in bytes from 1 through 9,223,372,036,854,775,807 (default 8 MiB).
`concrete build` checks it on each linked image before publishing. On
`aarch64-linux` the final-image checker computes the image's stack bound from its
exact bytes, on both backends. A bound above the limit, or an image the checker
does not accept, is refused with a `POLICY` diagnostic (exit 1) that cites the key
in `Concrete.toml`, and nothing is published. The other targets have no
final-image checker yet, so there a manifest that sets the key is refused after
the source is checked and before any native job runs.

Without the key, every bound the checker establishes is within the default (it is
at most 128 KiB), and an image without a bound is built and reported as
`notEstablished`. The build publishes each image's bound, its status and premises,
and the verdict in `<backend>.stack-fact`; `concrete facts` lists the status per
backend and target. The bound does not say that the system provides that much
stack.
See the [stack policy decision](../decisions.md#amendment-2026-12-06-stack-budget)
and its [landing note](../decisions.md#landed-2026-12-16-stack-budget).

### Refused programs

`concrete build` compiles by the *checked route*: it refuses a program unless it can prove that every
addition fits in a `u8`. The compiler has a second route, the *unchecked route*, which checks each
addition when the program runs and stops the program with a trap on overflow. Only the project's tests
use it; no option of `concrete build` selects it. The theorems below cover both routes.

A build that does not succeed publishes nothing and prints the reason on stderr. The message starts
with the kind of failure. It names the rule and the place when there is one. These are real outputs of
`concrete build` on test programs of this repository:

```text
tests/slice0/overflow.con: fn main() -> u8 { return 200 + 100; }
CORE-CHECK: checker refusal: addition at 1:30 (byte 29) is not proved to fit u8 [rule ConcreteSpec.Core.Slice0Rules.AdditionFits@1, tests/slice0/overflow.con:1:30, bytes 29..30]

tests/slice0/multiply.con: multiplication is not in slice 0
SLICE-0: not supported in slice 0: program uses a form outside the slice-0 fragment [rule ConcreteSpec.Core.Slice0Rules.AdmittedProduction@3, tests/slice0/multiply.con:1:29, bytes 28..29]

tests/slice0/unannotated.con: a binding without its type
SYNTAX: syntax error: unexpected token at byte 24 [rule ConcreteSpec.Core.Slice0Rules.Parsed@1, tests/slice0/unannotated.con:1:25, bytes 24..25]

tests/slice0/lcb_value_limit.con: a valid program that is too large for the LCB backend
BACKEND-LIMIT: incomplete (LCB backend: values: 1924 exceeds limit 488)
```

The last program builds with `--backend llvm`. Without `--backend`, a limit of one backend stops the
whole build.

| Exit status of `concrete build` | Meaning |
| --- | --- |
| 0 | The build is published. |
| 1 | The source, the form of its path, or `Concrete.toml` is refused, including a `Concrete.toml` that is too large or cannot be read; or the stack limit is not met. |
| 2 | The build did not finish: the source exceeds a size limit, an integer literal has more digits than the scanner reads (`RESOURCE: integer digit at byte … exceeds limit …`), a work or backend limit is reached, the backend does not support something, or a tool or another file operation fails. |
| 3 | The command line is wrong, for example a source file whose name does not end in `.con`. |
| 4 | An internal error of the compiler: a parser transition the tables do not allow (`INTERNAL: compiler failure: invalid parser transition`), a Core checker refusal that cites no location, or another internal failure. On a slice 0 source the production run reports none (`Driver.NoOverRefusal.no_internal_failure`, below). |

The fixture list [tests/manifest.tsv](../../tests/manifest.tsv) has the expected result of every test file
under `tests/` except the slice 0 review programs (`tests/slice0/review/*.con`), the goldens under
`tests/golden/` and the slice 1 conformance suite (`tests/slice1/conformance.jsonl`, which holds its own
expected results). The [specification's list](../grammar/slice0-fixtures.json) has the expected result of
every program under `tests/slice0`, the review programs included, and CI runs each of them against the
specification and both builders. [Refusal.lean](../../Concrete/Refusal.lean) defines the kinds and the exit statuses.

## Proof boundary

Each row is one theorem that the Lean kernel checks. Every row covers both routes, and every row is
about a build that succeeds. Where the *Assumes* column names premises, the claim is conditional on
them; see [Assumptions](#assumptions).

| Backend | Target | From | To | Theorem | Assumes |
| --- | --- | --- | --- | --- | --- |
| LCB | all three | the bytes `concrete build` reads | the compiler's LCB output (`LCBInput`), before it becomes machine code | `Concrete.Driver.bytes_refines` | the compiler run succeeds; nothing else |
| LCB, with an image-validated receipt | AArch64 Linux | the bytes `concrete build` reads | the linked image | `Concrete.NativeImage.Receipt.issue_bytes_image` | the source loads and the build issues the receipt. The conclusion itself holds only under the launch conditions, and a real run also needs the premises the receipt lists |
| LCB, any other image | all three | the LCB output | the linked image | `Concrete.Slice0EndToEnd.registered_lcb_image` | the compiler run succeeds, the native steps consume its output exactly, and the LCB premises |
| LLVM | all three | the bytes `concrete build` reads | the two LLVM modules, `component.ll` and `launcher.ll`, as the trusted interpretation of LLVM reads them | `Concrete.Driver.bytes_refines_llvm` | the compiler run succeeds, and the LLVM printer premise |
| LLVM, every image | all three | the source program's observations (exit status, trap and stderr) | the linked image, which is not independently checked | `Concrete.Slice0EndToEnd.registered_llvm_image` | the compiler run succeeds, the native steps consume its output exactly, the printer premise and the LLVM premises |

To apply any row to a run of the `concrete` executable, you also trust the Lean kernel, compiler and
runtime. The [trust report](TRUST_REPORT.txt) states on one page what is proved, assumed, tested only
and not covered; its [appendix](TRUST_REPORT_APPENDIX.txt) gives every claim and premise in full.

On aarch64 Linux, an LCB build with an image-validated receipt (`lcb.image-receipt`) has a
proved image step: `Concrete.NativeImage.Receipt.issue_bytes_image` goes from the bytes
`concrete build` reads to the traced image, without the LCB premises below. The launch conditions are
inside its conclusion, and the receipt lists the premises that stay open, the image's stack budget
among them. Compiled code makes the receipt's checks when `concrete build` writes it, so the receipt
alone relies on the Lean compiler. For a published image, the release audit, `concrete verify` and the development CLI's
`concrete verify-image`, has the Lean kernel check that the exact `lcb.exe` passes the same checks
(`Concrete.Native.Verify.lcbImage_sound`); the kernel does not read the receipt file. That the
trace records what the operating system ran is a premise of its own.

Every other image claim is conditional. The two image theorems cover every build whose native steps
consume the compiler's output exactly (`Concrete.Premises.RegistryLCBHandoffs` and
`Concrete.Premises.RegistryLLVMHandoffs`). On LCB, that output is the `LCBInput` carrier, not the
files `lcb_body.s` and `lcb_rt.ssa`. On LLVM, the printer premise gives that every behavior the
trusted interpretation of LLVM gives the exact two modules is a behavior of the source program, and
the image theorem relates the source program's observations, not its traces, to the modeled process
of the image. The verifier's reference registry
registers aarch64-linux only (`ImageTheorem.nativeReference`); no driver-attested
build instantiates the premises of either theorem with it.
The conditional claim applies to the exact linked `lcb.exe` or
`llvm.exe` bytes produced by the build for its target (x86_64 Linux, AArch64
Linux or Apple Silicon macOS), under the applicable named premises below.
Slice 0 closes with that claim still conditional for LLVM images: they are not independently
checked, and checking them is slice 1 work
([owner, 2026-12-16](../decisions.md#decided-2026-12-16-llvm-images-slice1)). For LCB images,
closure also requires the final-image checker ([R-0754](../../ROADMAP.md#r-0754)).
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

`Driver.NoOverRefusal.accepted_or_stopped` states what the run does with a slice-0 source no rule
forbids, on either route and at every profile. It is accepted, or it stops at a named budget (the
digit limit, SSA checker work, BIR frame slots, trap sites or an LCB job limit). The two metered or
limited validators are complete: given the work it needs, the SSA renaming check accepts the SSA the
producer builds from the program (`Driver.NoOverRefusal.RenamingWork.accepts`), and LCB's admission
of the function body refuses the emitted body only at a job limit
(`Driver.NoOverRefusal.body_admitted`). Each budget stop states the measurement
of the run's own program (its SSA check's work, its SSA's frame slots, its BIR's trap sites, a
size of its LCB body job) and that it is above the limit (`Driver.NoOverRefusal.BudgetStop`).
By `Driver.NoOverRefusal.no_internal_failure`, the CLI reports no failure of that run on a
slice-0 source as internal (exit 4). The other steps of `concrete build` (its source token and nesting
limits, its native tools and its stack policy) are outside these theorems.

`refusal_sound` also fixes the primary span: the refused source breaks the reported rule at
exactly that span (`Driver.Refusals.ForbidsAt`), and at no other (`forbidsAt_unique`):

| Rule | Primary span |
|---|---|
| `Lexed@2` | the byte at the first source failure, or a byte-order mark's three; otherwise where reading the first text that is no whitespace, comment or token stops; whether it should start at that text's first byte awaits a ruling (F3) |
| `Parsed@1` | the first unexpected token: the tokens before it have a continuation with a derivation, and those through it have none; or the zero-width end of the file |
| `AdmittedProduction@3`, `DecimalLiteral@1` | the first out-of-slice event |
| `LocalBound@1`, `ExpectedTypeLiteral@1` | the operand |
| `NamedBinding@1`, `FreshLocal@1`, `UnreservedLocal@2` | the binder's name |
| `EntryName@1`, `ReachableBody@1`, `Returns@1` | the function name; the statement after `return`; the closing brace |
| `LiteralTyped@1`, `AdditionFits@1` | the first literal operand that does not fit; the addition |
| `LocalsUsed@1` | the `return`; whether it should be the unused binder awaits a ruling (F1) |

F1 and F3 are the findings of `ConcreteChecks/IndependentSpec/Compare.lean`;
`Driver.Refusals.ForbidsAt.ruled` states what each ruling must admit for the reported span to be
the decided one. No decision was found that fixes the span of `EntryName@1`, `FreshLocal@1`,
`ExpectedTypeLiteral@1` or `LiteralTyped@1`: for these the table records what is reported.

Manifest refusals precede the driver entry. `Driver.ManifestRefusals.decodeManifest_refused` states
that the manifest breaks the cited rule at the cited span; for malformed or too deeply nested text
that span is where the specification's own recognizer stops, except that a malformed bare value is
cited whole (`Manifest.WholeBareValue`). The spans no decision fixes are
listed in that module's header.

The theorems do not cover the source limits: before the driver entry, `concrete build` lexes
the source and refuses one with more than 8,192 tokens (`Driver.tokenLimit`) or whose `(` and `{`
nest deeper than 256 (`Driver.nestingLimit`) as a resource limit under `Slice0Rules.WithinLimit@1`
(`RESOURCE`, exit 2). It cites the first token past either limit, for example
`RESOURCE: delimiter nesting at byte 280 exceeds limit 256 [rule ConcreteSpec.Core.Slice0Rules.WithinLimit@1, main.con:1:281, bytes 280..281]`.

A refusal that cites a rule at a place in a source file or in `Concrete.toml` names it as
`path:line:col`, followed by the byte range: the path is relative to the project root, the line and
the column are 1-based, and the column counts UTF-8 bytes, as in the trap line. CRLF, a lone CR and
a lone LF each end one line. `lineAt_columnAt_prefix` in [Refusal.lean](../../Concrete/Refusal.lean)
states what the line and column are for every source and offset, and
`Refusal.Site.renderIn_file` and `Refusal.Site.renderIn_manifest` that the citation prints them. A
refused `SOURCE` argument is cited by bytes of the argument (`path, bytes 0..1`), which is not a
file; a stack-policy refusal cites its backend.

The registered parser is not tail recursive: its stack grows with the token count, even at
delimiter depth 1, and with the nesting. Without the limits a long enough source (for example
`return 1 + 0 + … + 0;` with two million terms) aborted the process (status 134). The limits are
sized for an 8 MiB stack (`LEAN_STACK_SIZE_KB=8192`; Lean runs `main` on a thread with a 1 GiB stack
by default, which `ulimit -s` does not set), and the sources measured at the limit need at most
half of it.
`Driver.sourceLimitRefusal_spec` states which sources the limits refuse; the stack measurements
behind them are in the [module header](../../Concrete/Driver/SourceLimits.lean), and every function
of the build that recurses on the native stack is classified in [NATIVE_STACK.md](NATIVE_STACK.md). A source the
lexer refuses is not measured, and the limits preempt every later refusal of the sources they
refuse. `NamedBinding@1` is not counted: the slice-0 grammar has no wildcard binding.
The [module header](../../Concrete/Driver/Refusals.lean) lists the open links.

Outside the theorems, every program of the slice-0 grammar with at most 19 tokens, over a fixed
set of names and literals, was given to the compiler on both routes, and the result compared with the
specification's. This is a test, not a proof. On each Linux target every comparison agreed:

* 820,444 cases were given to the compiler: 410,222 programs, each on the two routes;
* 803,379 of them should be refused. Each was refused, with the rule and at the place the specification
  gives. No executable is built for these;
* 17,065 should be accepted. Each was built by both backends, both executables ran, and their exit
  status, stdout and stderr were compared.

| Target | Host | Commit | Harness | Longest of 8 shards | From the start of the builders' job to the end of the last shard |
|---|---|---|---|---|---|
| AArch64 Linux | GitHub `ubuntu-24.04-arm` | `d9bbc55db` | v5 | 2 h 24 min | 9 h 38 min |
| x86_64 Linux | `concrete-ci-2` | `8b081a3fc` | v5 | 1 h 06 min | 4 h 38 min |
| AArch64 Linux | GitHub `ubuntu-24.04-arm` | `82d0cff2d` | v6 | 3 h 13 min | 12 h 25 min |
| x86_64 Linux | `concrete-ci-2` | `82d0cff2d` | v6 | 1 h 03 min | 4 h 41 min |
| AArch64 Linux | GitHub `ubuntu-24.04-arm` | `b00910a40` | v6 | 3 h 11 min | 13 h 04 min |
| x86_64 Linux | `concrete-ci-2` | `b00910a40` | v6 | 1 h 00 min | 4 h 23 min |

The first two are CI runs 49806893732 and 49931517281, started on 2026-12-16; the next two are CI runs
50397934393 and 50397929999, started on 2026-12-18 with the current harness, which also compares the stage
of a refusal; the last two are CI runs 50571042268 and 50571043958, started on 2026-12-20 at `b00910a40`
(#379 as merged), with the same harness. Each run has two shards running at a time. Whether 19 tokens is the bound the project's rule
("the largest that runs in one night") gives is not yet decided, and neither is whether the fixed names and
literals stand for every slice-0 program ([R-0756](../../ROADMAP.md#r-0756)).

CI independently re-checks all theorems of `ConcreteSpec` and
`ConcreteSpecEvidence` on every pull request, and those of `Concrete` before each merge and on main,
with con-leche in verified mode and nanoda. The [re-check](../../scripts/proofs/external.sh) includes every
theorem's transitive declaration dependencies and verifies that the exported
declarations match Lean's environment. Eight checkers have also run on slice 0's main theorems on x86-64
and AArch64. Seven accept them; the eighth, kefir, gives no verdict, because an allocation fails under
the run's 12 GiB address-space limit ([record and commits](../../scripts/proofs/README.md)).

These are tests, not proofs. CI runs the first four before every merge:

* **Fixtures.** Each row of [tests/manifest.tsv](../../tests/manifest.tsv) runs on x86_64 Linux and on
  Apple Silicon macOS, not on AArch64 Linux. A row that expects an exit or a trap builds and runs the
  program. Most rows that expect a refusal check only its exit status and kind.
* **A second semantics.** The rules of slice 0 were written a second time, independently, and the two
  versions are compared on a fixed set of files. They accept the same files there, with the same
  results. They do not agree on every refusal: six differences are known, F1 to F6. In each, both
  refuse the file, but they differ in the rule, the place, or the slice they say the program needs.
  Slice 0 closes with the current messages ([owner, 2026-12-17](../decisions.md#decided-2026-12-17-current-messages),
  [the six differences](../../ConcreteChecks/IndependentSpec/Compare.lean)).
* **The processor model.** The image checker uses a model of AArch64 instructions. It is compared with
  an AArch64 Linux processor on a fixed subset of instructions ([report](isa-conformance.md)).
* **The stack bound.** On AArch64 Linux, the stack that two programs use is measured on the processor,
  for both backends, and must be within the published bound.
* **Wrong compilers.** Small errors were put into the compiler on purpose, to see whether a theorem or
  a test stops each one. This runs on demand ([catalogue](WRONG_COMPILER.md)).

## Assumptions

A premise is a statement the proofs use and do not prove. This summary describes the premises in
words. For their ids and exact statements:

- the generated [trusted-base table](../compiler/STAGE_INTERFACES.md#slice-0-trusted-base) lists every
  premise, with its kind (implementation, toolchain or environment) and its status. Its last column
  says which premises about the image stay open for an image with an image-validated receipt;
- `concrete facts` prints the same list. Its two `composed` lines, one for each backend, end with the
  premises that are open between the theorem and a running image.

In short:

- For native LLVM, the registered printer premise applies the printer proposition to
  the exact output. Further premises cover module well-formedness, interpretation
  and object compilation.
- For native LCB, one premise covers the Linux path and another the macOS path.
  Runtime lowering and assembly have separate premises.
- Both backends assume premises for link inputs, linking, exact image decoding and
  execution in the decoded model, loading and machine-model fidelity, runtime entry,
  and trap rendering on stderr.
- Four environment premises cover launch admission, stack availability, scheduling,
  and stderr and exit. A separate premise covers the stack Linux provisions before an
  aarch64-linux image's first instruction, which depends on the stack rlimit and the
  argument sizes; `ImageClaim.checkedStackAdequate` concludes only the image-stack
  proposition `ImageStackAdequate` from a checked proved-stack claim.
  That the process model describes the real operating system is a premise of its own. A
  further one says that AArch64 hardware executes a fixed subset of instructions as the model does.
- On macOS, you also trust Apple's `dyld` and `libSystem`. The catalog has no separate premise for
  them; the [package page](../../nix/README.md#native-policy-contract) states the assumption for the
  startup of `concrete` and its tools.
- An LCB image with an image-validated receipt does not rest on the premises about LCB lowering,
  assembly, linking, image decoding, runtime entry and trap rendering. The other
  premises that apply to LCB stay open.
- A build orchestration premise binds the driver's actual invocations and retained
  inputs to the build handoffs: the Lean runner records the native invocations
  and bytes, and accepted traces establish the exact handoffs. A digest-binding
  premise covers collision resistance for replay digests and published artifact
  inventories. `concrete verify` adds one: the digests it gives the kernel identify
  the library the kernel runs in.
- The distributed tool relies on premises for the Lean kernel, compiler and
  runtime. The [premise catalog](../../Concrete/PremiseCatalog.lean)
  records the current identities and their scope.
- The CLI stages output in a fresh sibling directory, checks its inventory, flushes
  the receipt and publishes by one rename to an absent destination. It refuses any
  existing destination. The exact inventory guarantee assumes both the
  output-directory exclusivity premise and complete successful directory enumeration
  under the Lean runtime premise. Lean 4.35's POSIX `readDir` accepts a null `readdir` result as
  the end of the listing without checking for an enumeration error. Its pure Lean
  filesystem API supplies no separate completeness check. Publication provides no
  power-loss durability guarantee.
  [Lean 4.35 runtime source](https://github.com/leanprover/lean4/blob/v4.35.0/src/runtime/io.cpp#L1076-L1097)

## Unsupported

Windows, Intel macOS, freestanding targets and non-Nix installation are outside
the day-one scope. Language features outside the subset above are unsupported,
including other types and arithmetic, mutable bindings, branches, loops,
function calls, modules, borrowing and I/O. On aarch64-linux, an image whose
stack-fact file reports an established bound needs at most that much stack, and a build whose manifest
sets the limit publishes no other image; that the system provides that much stack is a premise. No other
guarantee covers runtime resource exhaustion.

## Waits for the signed release

No signed release, build attestation or countersignature exists yet
([what the release must have](../decisions.md#closure-2026-12-07-release)). When it exists, this section
will give:

- the version, commit and date of the release;
- the Nix command that installs that release, instead of the current checkout;
- the commands that check its signature and its build provenance;
- the result of the [exhaustive run](#proof-boundary) repeated on the release candidate;
- the [kernel audit](../LANDING.md#release-audit) run that accepted the release's exact commit.
