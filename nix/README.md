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
bootstrap seed.

[QualifyToolchain.lean](QualifyToolchain.lean) (`nix run .#qualify-toolchain`) runs on a host
outside any Nix build, from a clean checkout; it evaluates the flake at the checked-out commit.

- `record SYSTEM RECORD.json [--jobs N] [--cores N] [--max-checks N] [--journal DIR]` realises
  every derivation of the closure, then rebuilds each one that is not fixed-output with
  `nix-store --realise --check --keep-failed`: the daemon builds it again in its sandbox from its
  inputs and compares the result with the stored output, which came from cache.nixos.org or an
  earlier local build. A differing rebuild is kept as `<output>.check` and its NAR hash recorded.
  Fixed-output derivations (sources pinned by hash) are not rebuilt. It then builds
  `packages.<system>.concrete` and `checks.<system>.native-tool-policy` (the release archive's Lean)
  and compares them file by file with the from-source package, fixtures and check, and runs
  `concrete build` on every program of `tests/golden/native_image/<system>/` with both installed
  CLIs in the same directory, comparing exit status, stdout, stderr and every output file with
  each other and each image with the committed one. Programs the CLI refuses (the unchecked-route
  `trap.con`) have their images compared with the committed ones by the policy check instead.
  `--jobs` rebuilds run at once with `--cores` cores each (default 2 × 4). Each finished rebuild is
  appended to the journal (`RECORD.journal` by default), keyed by derivation path, which
  determines the build, so an interrupted run resumes and a later commit reuses the results for
  derivations it shares (a `failed` rebuild observed nothing and is tried again; when one
  derivation has several results, a difference outranks an identical rebuild, which outranks a
  failure); a journal is only valid on the host that wrote it. A malformed line other
  than a final line cut short (which is checked again) is refused. `--max-checks` bounds the rebuilds of one invocation; the rest
  stay `not-run`. Exit 0: complete, no finding; 1: findings; 2: incomplete.
- `compare FIRST.json SECOND.json` refuses records of different commits, systems or toolchain
  derivations and two records of one machine, then lists as findings every output whose NAR hash
  differs, a different seed, every artifact digest that differs across the hosts, and each host's
  own findings and incomplete observations. Exit 0 only when there are none.
- `control SYSTEM RECORD.json` is the control. The planted nondeterminism: an overlay used only by
  `legacyPackages.<system>.toolchainControls.planted-musl` makes the static musl the policy links
  write 16 random bytes into its output. The control requires the unplanted musl to be a derivation
  of the toolchain closure, its rebuild through the same check as `record` to be `identical`, and
  the planted one's to be `different`. On the given real record it requires the decoder to refuse
  another version or format, an extra field, a duplicate derivation and stored findings that the
  contents do not imply, `compare` to refuse the record against itself, and a copy under another
  machine identity with one changed NAR hash to add exactly that one finding.

The record (format `concrete-toolchain-record`, version 1; the decoder accepts that format and
version only, with exactly its fields) holds the commit SHA, the system, the host (`uname -a`, the
CPU model from `/proc/cpuinfo`, `nix --version`, and the SHA-256 of `/etc/machine-id`, which tells
hosts apart without publishing it), start and end times in UTC, the toolchain derivation, the seed,
every derivation of the closure with each output's NAR hash, signers and whether it was built
locally, and its check result (`identical`, `different` with the rebuild's NAR hashes, `failed` with
the log tail, `not-run`), the artifact and committed-image digests, and the findings and incomplete
observations, which the decoder recomputes from the contents and requires equal.

The seed is derived from the graph: the outputs of fixed-output derivations some derivation of the
closure runs as its builder, with every fixed-output input of that derivation. For the pinned
nixpkgs it is, on `x86_64-linux`, live-bootstrap's stage0-posix: `hex0-seed`, `hex0-1.9.1` (hex0
assembled by that seed from its source, a fixed-output derivation pinned to the seed's own hash) and
the `stage0-posix-1.9.1-source` tree, which only a binary cache can supply; on `aarch64-linux`, the
`bootstrap-tools.tar.xz` tarball and the `busybox` that unpacks it. Each record lists the seed's
store paths with their NAR hashes. The other fixed-output derivations of
the closure are sources, each pinned by hash; on 2026-12-12 their names were read on
`x86_64-linux` for prebuilt binaries, and the only one, Rust's upstream bootstrap compiler, reached
the closure through Nix's manual and `git`, which the package (`nix-cli`) and the Lean build
(`gitMinimal`) no longer use. The rule names a builder seed; a prebuilt binary used as an ordinary
input would not match it, so a new binary input has to be found by reading those names again.

A host qualifies with these commands (the coordinator provisions the hosts; each needs a
multi-user Nix with the sandbox on and about 100 GB free):

```sh
git clone https://github.com/lambdaclass/concrete && cd concrete && git checkout <SHA>
nix run .#qualify-toolchain -- record <system> record-<host>.json --jobs 2 --cores 4
nix run .#qualify-toolchain -- control <system> record-<host>.json
# with both hosts' records in one place:
nix run .#qualify-toolchain -- compare record-<first>.json record-<second>.json
```

The `toolchain-from-source` workflow (`.github/workflows/toolchain-from-source.yml`, dispatch only)
runs `record` on two named runners and `compare` on their records.

How this differs from the done-when's wording: the closure is not built in a fresh store with
binary substituters disabled. On a host where the user is not a trusted Nix user and unprivileged
user namespaces are off (this host), only the daemon can sandbox builds, and it builds a store path
only when it is missing. `--check` makes the daemon rebuild each derivation locally from the inputs
the store holds and compare; equality for every derivation, by induction from the seed, means the
closure equals what a build without substituters would produce on that host. It is a test of each
derivation once, not a proof.

Not reproduced from the archive, so the comparisons of the package built with each Lean list
differences rather than show equivalence: the from-source Lean's runtime is compiled by the Nix
clang stdenv rather than Lean's bundled LLVM toolchain against static GMP, libuv and OpenSSL from
nixpkgs, the bundled CaDiCaL 2.1.2 is built with its build date and host name replaced by
constants (the first record found them making it differ on every build), `leantar`, `lean4lean`
and `nanoda` are not built, and Lean's stage0 (C generated from Lean sources, committed at the tag)
is trusted as source. `Lean.githash` is the fetched commit, as in the archive.
