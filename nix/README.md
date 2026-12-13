# Slice 0 Nix package

Nix is the supported installation route for `x86_64-linux`, `aarch64-linux`, and
`aarch64-darwin`. Install with `nix profile add .#concrete` or run
`nix run .#concrete -- help`. The package provides `build`, `help`, `facts`,
`--version`, and `check-native-policy`. The app starts the Lean executable directly, and
`concrete build` runs no shell or Python: it selects the registered outputs, verifies the
anchored policy, and runs the typed build plan through the Lean runner.

## Build plan and runner (7d.2)

`concrete build SOURCE.con -o DIR [--backend llvm|lcb]` uses the development CLI's selection
(`Concrete.Driver.selectBuild`). [Plan.lean](../Concrete/Native/Plan.lean) builds each backend's
plan from the selected output and the policy: LLVM compiles `component.ll` and `launcher.ll` and
links the two objects; LCB assembles the body `EmitLCB.assemble` produces, lowers the runtime shim
in process through the pinned LCB library (no `lcb` executable), assembles it and links the two
objects. [Runner.lean](../Concrete/Native/Runner.lean) runs the plan in a fresh stage beside
`DIR` and records a trace: each job's step, executable bytes, ordered input bytes, output bytes,
stdout, stderr and exit status. [Trace.lean](../Concrete/Native/Trace.lean) accepts a trace
only if it ran the plan's jobs in order, each exiting 0, every executable and pinned input of the
policy's digest and every stage input the registered root or the earlier output of its name;
otherwise it names the first failing job and reason. The plans are run a second time in a private
replay directory and must write the same bytes. The runner also re-reads every retained artifact after
both backends finish, before preparing the inventories.
[Handoff.lean](../Concrete/Native/Handoff.lean) proves
that an accepted trace establishes `RegistryLLVMHandoffs` and `RegistryLCBHandoffs` (ISS-0157)
at the plan's profile and composes them with the chain composer into the traced image's source
correspondence; the theorem-chain gate pins those statements. That a trace records what the
operating system ran remains `P_build_orchestration`.

`DIR` receives the roots, the objects and images, each backend's `sha256sum` inventory
(`<backend>.link.sha256`) and trace (`<backend>.trace`, with the stage directory written `.`),
and `runtime-premises.txt`. Both CLIs build in a fresh sibling stage, validate the
file inventory, flush output and rename the stage once to an absent `DIR`. An existing
entry is refused, including a published generation. `P_output_directory_exclusive` protects
the resolved destination and its ancestor entries from destination resolution through
rename or cleanup, and protects the owned stage from acquisition, including filesystem aliases. A process interruption
can leave a stale stage, which later builds never reuse. There is no fsync or host-failure
durability guarantee. Replay catches incomplete output after power loss. The Bash native
helper and its Python writer serve the independent compiler checks. For publication
qualification, setting `CONCRETE_PUBLICATION_CONTROL=wait` makes either CLI wait after
flushing the receipt until it reads `publish` on stdin. The controller can inject a
non-empty destination or terminate the blocked CLI at that point.

`nix/RunnerControls.lean` runs in the package build: both backends' real runs are accepted and
their images exit 42 with empty streams. Each negative control checks its exact rejection reason
for reordered jobs, substituted local and pinned link inputs, a missing job, an alternate linker
path, executable bytes, invocation metadata, LCB lowering and an extra analysis job. The extra
job runs the stack analyzer's pinned `llvm-objdump` disassembly through the same runner.
The controls also check unauthorized executable and launcher identities, refusal of
occupied destinations, cleanup on an injected pre-rename failure, and a fresh
publication after an interruption. The installed CLI qualification also exercises occupied paths, a real stdout failure,
pre-rename refusal, and recovery after interruption.

## Native policy contract

Import [NativePolicy.lean](NativePolicy.lean). At startup, resolve the
executable's installation root and read `share/concrete/tool-policy.json`.
`load target digest path` first hashes the exact bytes with SHA-256 against
`nativePolicyDigest` from the build-generated `PolicyAnchor.lean`. The same
module supplies the compiled-in target. A policy cannot supply its own anchor.
Schema 2 uses Lean's compact JSON with sorted keys and a final LF. Its file
and NAR digests are lowercase hexadecimal SHA-256. A file entry binds the
declared path, fully resolved path, and bytes. A tool entry adds its pinned
LLVM revision. The decoder selects a typed platform with Linux musl inputs or
the macOS SDK input. The policy records the Nix reference graph's NAR hashes
and the individual shared library identities. The Darwin policy binds the
environment launcher's declared path, resolved target and bytes, and the SDK
library stubs reached through reexports in linker traversal order.

Use `verifyFiles` before starting native jobs, and execute the same validated
policy for build and replay. The pure policy types, decoder and job constructors are
[Concrete/Native/Policy.lean](../Concrete/Native/Policy.lean); process start and pinned reads are
[Concrete/Native/Process.lean](../Concrete/Native/Process.lean), shared by the policy tools and
the runner. The immutable Nix store provides stable path
resolution and bytes between verification and use. The Linux CLI is a static
PIE linked with pinned Nix glibc and has no ELF interpreter. Its generated Linux
programs use static musl. The pinned Lean archives depend on glibc-specific
symbols including `__fprintf_chk` and `gnu_get_libc_version`.

The **trusted macOS process startup** assumption covers dyld and Apple system
libraries loaded before Lean starts the CLI or its native tools. The Darwin CLI
rejects loader overrides it can observe before dispatch. The startup assumption
also requires the caller to exclude loader overrides before dyld starts.
Native child jobs specify their complete environment and disable inheritance.
On Darwin, policy jobs supply their environment through policy-verified GNU
`env -i` after exec, avoiding Lean 4.35.0's pre-exec `setenv` call with a
null environment. Verification checks that the installed launcher path matches
the compiled-in path and checks the launcher and its Nix dylibs alongside the
other pinned files. The runner records the verified launcher bytes. Dispatch
rejects malformed environment keys and, under GNU `env`, command paths
containing `=`, which the launcher would interpret as assignments.
Linux jobs spawn directly. The package tools and native jobs share the
deployment target in `policy-platform.nix`.

`Policy.compile` consumes LLVM IR and `Policy.assemble` consumes assembly.
Both use the pinned unwrapped clang with the integrated assembler and disable
default driver configuration. `Policy.link` receives the backend's ordered
objects and `Policy.inspect` selects the target's image inspector. Each
returns a `Job` with these fields.

| Field | Meaning |
| --- | --- |
| `executable` | Declared path used for argv dispatch, resolved executable path, byte SHA-256, tool revision |
| `launcher` | Pinned clean-environment launcher on Darwin |
| `argv` | Literal argument vector, excluding argv[0], with no shell parsing or late substitutions |
| `env` | Entire environment, including a deterministic locale, time zone and timestamps, with stage-local TMPDIR where needed |
| `cwd` | Stage directory, checked against the runner’s directory |
| `outputs` | Ordered output paths relative to the stage |
| `orderedInputs` | Typed sequence of stage paths and pinned file identities in consumption order |

Linux link order is `crt1.o`, `crti.o`, the supplied objects, `libc.a`,
`crtn.o`. All four pinned inputs come from musl's runtime output.
Darwin links the supplied objects and the SDK's `libSystem.tbd`. The trace also records
the SDK reexports read implicitly by the linker, in traversal order. The linked
Mach-O uses the host's `/usr/lib/dyld` and `/usr/lib/libSystem.B.dylib`.
The typed link job records these inputs. The image theorems still take the named
platform premises, including the loader and runtime premises. Replay of the image
receipt belongs to 7d.4.

The trace records the LLVM component and launcher, the LCB body and runtime SSA
input, the in-process lowering of that runtime input to assembly, and their
respective object and image bytes, with the complete typed jobs and their
input/output identities. The replay reruns the same plans.

## Qualification

Run `nix build .#concrete .#checks.<system>.native-tool-policy` on the native
host. Qualification first requires the installed `bin/concrete`, after Nix's
fixup on that platform, to have the SHA-256 the package build's spawn audit
recorded in the `fixtures` output (`packaged-concrete.audit.sha256`). The writer
and this reader share one record format (`Concrete.Artifact.Sha256.recordLine` and
`parseRecord`), and the whole record must parse. A control changes one byte of
the installed executable and requires the mismatch diagnostic; record controls
drop or duplicate the executable's entry, or the final line feed, and require
each rejection. The package builds a second installation of the same entry point with a
digest anchored to writable copies of the pinned inputs. After a successful
`check-native-policy`, it changes one input at a time and requires that command
to identify the changed path. This covers the SDK stubs reached through
reexports and, on Darwin, launcher byte substitution, symlink retargeting and
dylib byte substitution. The qualification derivation also substitutes the
policy JSON beside a copy of the release executable and checks dispatch and
loader environment controls.

Generation takes the runtime identities from the ELF loader listing or Mach-O
dylib listing. Qualification independently resolves ELF dependencies from
dynamic entries and Mach-O dependencies from the load commands. On Darwin,
generation records SDK inputs opened by ld64.lld and qualification derives
the SDK dependencies and order from the pinned TAPI stubs. The smoke checks
compare the linker's observed inputs against independently derived expectations.

Both registered producers run in two work directories. The check compares
retained files, executes the answer and overflow fixtures, checks static ELF
headers, and verifies the Darwin load commands and ad-hoc SHA-256 page hashes
in Lean. CI runs this check on each release target. Two independent hosts per
target remain the release reproducibility requirement.

## From-source toolchain qualification (R-0761)

`packages.<system>.toolchain-from-source` ([toolchain-from-source.nix](toolchain-from-source.nix),
`x86_64-linux` and `aarch64-linux`) is the slice-0 release (`mkRelease` in `flake.nix`) with one
substitution: Lean 4.35.0 is built from its tagged source ([lean-from-source.nix](lean-from-source.nix))
instead of taken from the release archive. Its outputs are the `concrete` package and fixtures
built with that Lean and the policy check, which links the slice-0 corpus images with the policy's
clang, lld and musl (or the aarch64-linux entry object) and compares them with
`tests/golden/native_image/<system>/`. No toolchain package is listed by hand: the toolchain is the
derivation closure of that output, which contains every derivation those builds use, down to the
bootstrap seed, and the closure's plain store inputs (`inputs.srcs`: builder scripts and patches
the evaluation copies into the store).

[QualifyToolchain.lean](QualifyToolchain.lean) (`nix run .#qualify-toolchain`) runs on a host
outside any Nix build, from a clean checkout; it evaluates the flake at the checked-out commit.

- `record SYSTEM RECORD.json [--jobs N] [--cores N] [--max-checks N] [--journal DIR]`:
  - Realises every derivation of the closure with binary substituters disabled
    (`--option substituters ''`, which a user who is not a trusted Nix user may set), so an output
    the store lacks is built by this host's daemon, never downloaded. An output this realisation
    added that is not registered as built here (`ultimate`, no signature) is a finding.
  - Rebuilds each derivation that is not fixed-output with
    `nix-store --realise --check --keep-failed`, also with substituters disabled: the daemon builds
    it again in its sandbox from its inputs and compares the result with the stored output, whatever
    its origin (cache.nixos.org, an earlier local build or this run). A differing rebuild is kept as
    `<output>.check` and its NAR hash recorded. Fixed-output derivations (sources pinned by hash)
    are not rebuilt.
  - Journals each rebuild (`RECORD.journal` by default) with the host identity, the NAR hash of
    every output it was compared with (read just before the check), the digest of its input closure,
    the result and the time. The input closure digest (`inputDigests`) is a Merkle digest over the
    build graph: it covers the NAR hash of every output and plain input below the derivation, a
    superset of what its rebuild's sandbox can read. An observation is credited only on the same
    host, to the same derivation path, while every output of the derivation has exactly those NAR
    hashes and its input closure has exactly that digest: a journal copied from another machine, an
    output collected and fetched or built again with other bytes, and a rebuild made against an
    input that has since been collected and built again with other bytes are not credited, and the
    derivation is checked again. The realised closure is rooted in `RECORD.journal/roots`
    (`nix build --out-link`), so a garbage collection between two invocations does not remove it.
    A `failed` rebuild observed nothing and is tried again; of several credited results, a
    difference outranks an identical rebuild, which outranks a failure. Each invocation writes new
    files, so a final line cut short by an interrupted write is dropped and never appended to; any
    other malformed line is refused.
  - Names the seed and scans for binary inputs (below), then builds `packages.<system>.concrete`
    and `checks.<system>.native-tool-policy` (the release archive's Lean) and compares them with
    the from-source package, fixtures and check (`toolchain-from-source`'s `concrete`,
    `concrete.fixtures` and `check` attributes): each output by NAR hash and file by file. Each is
    recorded as a tree with, on each side, the store path the evaluation gives, its NAR hash and a
    manifest (the SHA-256 of the side's file entries in the record). It runs `concrete build` on
    every program of `tests/golden/native_image/<system>/` with both installed CLIs in the same
    directory, comparing exit status, stdout, stderr and every output file; each program is a tree
    whose side exists exactly when that side's package has `bin/concrete`. The images of the
    checked-route programs (`answer`, the route the CLI builds) are compared with the committed
    ones; the unchecked-route `trap` images are compared with the committed ones by the policy
    check, and the CLIs' refusals of it with each other. Which programs are checked-route is fixed
    in advance (`checkedRoutePrograms`, after `EmitPolicyFixtures.lean`), not read from the
    outcome.
  - `--jobs` rebuilds run at once with `--cores` cores each (default 2 × 4). `--max-checks` bounds
    the rebuilds of one invocation; the rest stay `not-run`. It checks the record it wrote as
    `compare` does, including the listing taken here (below), and prints every gap, finding and
    incomplete observation. Exit 0: complete, no finding; 1: findings; 2: incomplete; 3: the
    record does not cover the checkout.
- `compare SYSTEM FIRST.json SECOND.json`, run in a clean checkout of the recorded tree, refuses
  (exit 3) a record that is not exactly the canonical encoding `record` writes, that does not hold
  together, or that does not cover what the checkout determines.
  - Holding together (the decoder, whatever the checkout): one NAR hash per store path; each seed
    entry an output of its fixed-output derivation with that output's hash; each binary input a
    fixed-output output or plain input; every artifact in exactly one tree, with a value of its
    kind (a SHA-256, a symbolic link with its target, `special file`; for `exit` a decimal 32-bit
    status, and for `stdout` and `stderr` a SHA-256 only), never empty; each tree side's manifest
    equal to its entries; a store-output side valid exactly when it has entries, with the
    closure's NAR hash when its path is in the closure; a corpus side present exactly when that
    side's package has `bin/concrete`, with its `exit`, `stdout` and `stderr`; each committed-image
    comparison's built digests equal to its corpus entry's (`<system>/<program>-<backend>.exe` is
    `corpus/<program>/out/<backend>.exe`, the program and the backend each a non-empty run of
    letters, digits and `_`, by the one parser (`imageName`) that also reads the committed image
    directory, where any other `.exe` name stops `record`, `compare` and `control`); and a checked
    derivation with its time and input closure digest.
  - Coverage (against the checkout): the same tree, system and toolchain derivation; exactly the
    derivations of the closure with their output paths and fixed-output flags; exactly its plain
    inputs; exactly the seed paths the graph names; for each credited rebuild, the input closure
    digest the record's own hashes give; exactly the checkout's nondeterminism list; exactly the
    trees `package`, `fixtures`, `policy-check` and `corpus/<program>` for each corpus program,
    the first three with the store paths the evaluation gives; and exactly the committed
    checked-route images with their digests.
  - It also refuses records of different trees, systems or toolchains and two records of one
    machine. It then lists as findings each host's own findings, incomplete observations and
    inventory differences, every output whose NAR hash differs, different plain inputs, seeds or
    binary inputs, and every tree side and artifact digest that differs across the hosts. Exit 0
    only when there are none.
  - Exact entries (against Nix's listing on the comparing host: `Expected.observe`, `narListing`
    and `Record.listed`). The manifest only shows that a record agrees with itself, and a listing
    taken by `record`'s own collector (`treeDigests`) would agree with whatever that collector
    wrote: a collector that skips a file skips it on both sides. So what a tree holds comes from
    Nix. `compare` runs `nix-store --dump` on every compared store output its own store holds and
    reads that NAR with a separate reader (`Nar.entries`, which does not call `treeDigests`; the
    two share only the SHA-256, which the NAR hash check covers for store outputs).
    The reader lists each regular file with the SHA-256 of the contents the NAR holds and each
    symbolic link with its target. The NAR hash is computed from the same bytes, so the listing is
    the one the recorded NAR hash names. `compare` also runs each such package's `bin/concrete` on
    every corpus program and lists each `out` directory the same way.
    The reader refuses anything but one NAR as Nix writes it: a length past the end, nonzero
    padding, an unknown tag, a name that is empty, `.`, `..`, holds `/` or NUL or is not UTF-8,
    a symbolic link target that is empty, holds NUL or is not UTF-8, names out of strictly ascending
    order, or bytes after the root. Directories are not entries,
    so the listing does not compare an empty directory or the executable bit. For a store output
    the NAR hash covers both; for an `out` directory neither is compared.
    A tree side whose output (for a corpus side, whose package side) has a recorded NAR hash that
    this store's NAR of that path has must have exactly the entries listed here (no entry missing,
    none extra, every value equal); otherwise the record is refused. A side this store does not
    hold with the recorded NAR hash is not listed: a finding (`... is not listed here`), never a
    pass, so `compare` exits 0 only when every side was listed here. A side of the other host is
    unlisted when this store lacks the path or holds other bytes for it; the latter is also a
    cross-host finding (its NAR hash differs). A corpus result the CLI gives differently on the
    comparing host refuses the record as well, with the differing entries named. The workflow runs
    `compare` with the first runner's labels; on a machine that holds none of the outputs, every
    side is such a finding.
- `control SYSTEM RECORD.json [--journal DIR]`, in a clean checkout of the record's tree:
  - Substituter probe: `legacyPackages.<system>.toolchainControls.substituter-probe` (GNU hello,
    which cache.nixos.org serves) is removed from the store and realised through `record`'s own
    `realise`; it must come back built here and unsigned. With substituters enabled it would come
    from the cache, signed, and the control fails.
  - Planted nondeterminism: an overlay used only by `toolchainControls.planted-musl` makes the
    static musl the policy links write 16 random bytes into its output. The unplanted musl must be
    a derivation of the closure whose rebuild through `record`'s check is `identical`. The planted
    one goes through `record`'s own path: its closure's input digests, the workers journaling to a
    control journal, `readJournal`, `credit` and `entriesOf`; the entry that path assembles must be
    `different` and, added to the real record, make exactly its finding in a record that still
    decodes.
  - Journal: on the real journal, a credited observation (an identical rebuild of a derivation
    with an input derivation) is no longer credited under another host identity, with one output's
    NAR hash changed, or with the NAR hash of one of its inputs' outputs changed while its own
    outputs stay the same (an input rebuilt with other bytes); a journal file ending in a cut line
    reads back without it, and a later invocation's entry reads back after it.
  - Record: on the given real record, the decoder refuses another version or format, an extra
    field, a duplicate derivation, stored findings the contents do not imply, a malformed store
    path, a duplicate `version` key, one path given two NAR hashes, a seed entry naming another
    fixed-output derivation, the last corpus program's `stderr` dropped (by its manifest, and with
    the manifests recomputed by the required entries), that `stderr` with a symbolic-link value,
    the first committed image's corpus entry dropped (Codex's round-3 probe, by the image binding),
    an artifact with an empty value and one empty placeholder per tree (each with the manifests
    recomputed). The record's entries must be exactly the ones listed here; then `compare`'s route
    (with that listing) refuses, with the manifests recomputed, a record without one `fixtures`
    entry, without one other `out` file of that corpus program, and without that image together
    with its image digests (each by the listing), and a store without the from-source package
    makes its side and its corpus sides a finding on both hosts. Codex's round-4 probe, a
    regression of `record`'s collector that skips `.trace` files, is planted in the collector
    itself (`treeDigests`, through a fault reference only this control sets), so every caller of
    `treeDigests` sees it: with it planted, `record`'s own collection (`collectTrees`) collects both
    records (the real one and the copy under another machine identity), which differ from the real
    ones by exactly the `.trace` entries, decode and cover the checkout, and `compare`'s own
    observation (`Expected.observe`) lists what this host holds. `compare`'s route refuses both,
    with exactly one refusal per record and side of each tree holding a skipped entry, naming those
    entries as missing. Had the listing reused `treeDigests` (the round-4 design) it would see the
    same fault and accept both records: round 6 restored round 4's `Expected.observe` in a scratch
    copy, and this control failed there. `compare`'s route also refuses two
    version-1 records with empty arrays and a bogus toolchain (and the same at the current
    version), a record missing one derivation, one plain input, one committed image, one seed path
    or one tree with its entries, a record of another tree, a record naming another cached package
    output, a rebuild credited against another input closure digest, another nondeterminism list,
    and the record against itself. With the real record and a copy under another machine identity,
    every listed nondeterministic output is a finding, and one changed NAR hash, or one changed
    cached package NAR hash, adds that cross-host finding.

The record (format `concrete-toolchain-record`, version 3; the decoder accepts that format and
version only, with exactly its fields, and only as the exact bytes `record` writes) holds the
commit SHA and its tree id, the system, the host (`uname -a`, the CPU model from `/proc/cpuinfo`,
`nix --version`, and the SHA-256 of `/etc/machine-id` and the host name, which tells hosts apart
without publishing them), start and end times in UTC of the invocation that wrote it, the toolchain
derivation, the seed (each path with its derivation and NAR hash), the binary inputs, every
derivation of the closure with each output's NAR hash (`null` when not valid) and, for each rebuilt
one, the credited check (`identical`, `different` with the rebuild's NAR hashes, `failed` with the
log tail, or `not-run`), the time it was observed and the input closure digest it was made against,
every plain input with its NAR hash, the nondeterminism list, the outputs realised but not built
here, the trees, the artifact and committed-image digests, and the findings and incomplete
observations, which the decoder recomputes from the contents and requires equal. `record` decodes
the record it wrote and reports a record that does not decode as a gap.

Known nondeterminism. [toolchain-nondeterminism.json](toolchain-nondeterminism.json) lists, per
system, each output whose rebuild is known to differ, with its derivation and the cause found by
comparing the two builds. Listing an output does not qualify it: the record copies the list,
`compare` refuses a record whose list is not the checkout's, a listed output's difference is still a
finding (its line ends with the cause and "not fixed"), and a listed output whose rebuild the record
does not show differing is a finding too, so the list stays exact. On `x86_64-linux` it names six
outputs of nixpkgs' closure, none patched yet (the owner's decision is pending): the bootstrap
`bash-5.3` (built with tcc) and `python-3.14.2` embed the date and time of their build; both
`coreutils-9.10` `debug` outputs carry `doc/version.texi` in their source overlay, which records the
build date; `llvm-21.1.8-dev`'s `LLVMConfig.cmake` records the build's parallel job count; and the
bootstrap `gcc-cxx-4.6.4`'s `libstdc++.a` lists its members in an order that depends on the order
the build finishes them. Each makes every run exit 1 until it is fixed.

A record names its source by tree as well as commit: the tree is what the evaluation reads, and it
survives the re-stamping of commits (new author or trailer, same tree) that changes their SHAs, so
`compare` requires equal trees, not equal commits. Find the commit of a tree on a branch with
`git log --format='%H %T' <branch> | grep <tree>`.

The seed is derived from the graph: the outputs of fixed-output derivations some derivation of the
closure runs as its builder, with every fixed-output input of that derivation. Binary inputs are
found by content: every fixed-output output and plain input is scanned for files starting with an
ELF or Mach-O header (archives are not opened, so a binary inside a compressed source tarball is
not seen). Both are checked against the committed inventory [toolchain-seed.json](toolchain-seed.json):
the seed must equal the inventory's, path and NAR hash; every binary input must be a seed path or
an inventory `binaryData` entry with the same NAR hash and number of binary files, and each
inventory entry with binary files must be found. Any other result is a finding. On
`x86_64-linux` the seed is live-bootstrap's stage0-posix: `hex0-seed`, `hex0-1.9.1` (hex0
assembled by that seed from its source, a fixed-output derivation pinned to the seed's own hash) and
the `stage0-posix-1.9.1-source` tree, and the binary data are the LLVM 21.1.8 source tree (898
files, all under `test/` or `unittests/` directories) and the kmod 31 source tree (22 files under
`testsuite/module-playground/`), and the plain input holding the four committed images of
`tests/golden/native_image/x86_64-linux/`, which the policy check compares its own links with byte
for byte. The inventory has no `aarch64-linux` entry yet: the first
`aarch64-linux` record reports its derived seed and binary inputs as findings, and they are added
after review (the seed rule gives the `bootstrap-tools.tar.xz` tarball and the `busybox` that
unpacks it). The rule that names the seed finds builders; the scan is what finds a binary used as
an ordinary input.

A host qualifies with these commands (the coordinator provisions the hosts; each needs a
multi-user Nix with the sandbox on and about 100 GB free):

```sh
git clone https://github.com/lambdaclass/concrete && cd concrete && git checkout <SHA>
nix run .#qualify-toolchain -- record <system> record-<host>.json --jobs 2 --cores 4
nix run .#qualify-toolchain -- control <system> record-<host>.json
# with both hosts' records in one place, in a checkout of the same tree:
nix run .#qualify-toolchain -- compare <system> record-<first>.json record-<second>.json
```

The `toolchain-from-source` workflow (`.github/workflows/toolchain-from-source.yml`, dispatch only)
runs `record` on two named runners and `compare` on their records.

How this meets the done-when's "binary substituters disabled": every realisation and rebuild runs
with substituters disabled, so nothing the record credits was downloaded by the run, and every
derivation that is not fixed-output is rebuilt here and compared with the stored output whatever
its origin. The store is not fresh: on a host where the user is not a trusted Nix user and
unprivileged user namespaces are off (this host), only the daemon can sandbox builds, and it builds
a store path only when it is missing, so outputs already present (many from cache.nixos.org) are
rebuilt with `--check` instead of being built from nothing. Equality for every derivation, by
induction from the seed, means the closure equals what a build without substituters would produce
on that host. It is a test of each derivation once, not a proof. The induction stops at a
derivation whose rebuild differs: `--check` rebuilds each derivation from the stored outputs of its
inputs, so a derivation above one of the differing outputs was rebuilt from that output's stored
bytes (on this host, those of cache.nixos.org or an earlier build), not from the bytes a build from
nothing would have given it, and its identical rebuild shows it reproduces from those bytes only.

Not reproduced from the archive, so the comparisons of the package built with each Lean list
differences rather than show equivalence: the from-source Lean's runtime is compiled by the Nix
clang stdenv rather than Lean's bundled LLVM toolchain against static GMP, libuv and OpenSSL from
nixpkgs, the bundled CaDiCaL 2.1.2 is built with its build date and host name replaced by
constants (the first record found them making it differ on every build), `leantar`, `lean4lean`
and `nanoda` are not built, and Lean's stage0 (C generated from Lean sources, committed at the tag)
is trusted as source. `Lean.githash` is the fetched commit, as in the archive.
