# Slice 0 Nix package

Nix is the supported installation route for `x86_64-linux`, `aarch64-linux`, and
`aarch64-darwin`. Install with `nix profile add .#concrete` or run
`nix run .#concrete -- help`. The package provides `build`, `verify-image`, `help`,
`facts`, `--version`, and `check-native-policy`. The app starts the Lean executable directly, and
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
(`<backend>.link.sha256`), trace (`<backend>.trace`, with the stage directory written `.`),
evidence receipt (`<backend>.receipt`) and pre-link certificate (`<backend>.certificate`), each
image's detached certificate (`<backend>.cert`) or the note of why it has none
(`<backend>.cert-refused`), the LCB image's image-validated receipt (`lcb.image-receipt`) or the note
of why it has none (`lcb.image-receipt-refused`), each image's stack fact (`<backend>.stack-fact`),
and `runtime-premises.txt`. Both CLIs build in a fresh sibling stage, validate the
file inventory, flush output and rename the stage once to an absent `DIR`. An existing
entry is refused, including a published generation. `P_output_directory_exclusive` protects
the resolved destination and its ancestor entries from destination resolution through
rename or cleanup, and protects the owned stage from acquisition, including filesystem aliases. A process interruption
can leave a stale stage, which later builds never reuse. There is no fsync or host-failure
durability guarantee. Replay catches incomplete output after power loss. The Bash native
helper and its Python writer serve the independent compiler checks. Neither CLI has a
publication barrier and neither reads `CONCRETE_PUBLICATION_CONTROL`. Publication qualification
uses separate entry points that run their CLI's code over the same transaction (`buildIntoWith`)
with operations whose `flush` then waits until it reads `publish` on stdin
(`Concrete/Native/PublicationControl.lean`): `concrete-publication-control` for the development
CLI (`scripts/checks/compiler/tests.sh`) and the package's `packaged-publication-control`
(`nix/PackagePublicationControl.lean`), installed only in the fixtures output, for the installed
CLI (`nix/QualifyPolicy.lean`). The controller can inject a non-empty destination or terminate
the blocked entry point at that point.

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
LLVM revision. The decoder selects a typed platform: x86_64 Linux with musl inputs,
aarch64 Linux with Concrete's entry object and no libc (the installed profile), aarch64 Linux with musl
inputs (comparison builds only), or macOS with the SDK input. The policy records the Nix reference graph's NAR hashes
and the individual shared library identities. The Darwin policy binds the
environment launcher's declared path, resolved target and bytes, and the SDK
library stubs reached through reexports in linker traversal order.

Use `verifyFiles` before starting native jobs, and execute the same validated
policy for build and replay. The pure policy types, decoder and job constructors are
[Concrete/Native/Policy.lean](../Concrete/Native/Policy.lean); process start and pinned reads are
[Concrete/Native/Process.lean](../Concrete/Native/Process.lean), shared by the policy tools and
the runner. The immutable Nix store provides stable path
resolution and bytes between verification and use. The Linux CLI is a static
PIE linked with pinned Nix glibc and has no ELF interpreter. The programs it
builds are static too: with pinned musl on x86_64 Linux, with no libc on aarch64 Linux. The pinned Lean archives depend on glibc-specific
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

The x86_64 Linux link order is `crt1.o`, `crti.o`, the supplied objects, `libc.a`,
`crtn.o`. All four pinned inputs come from musl's runtime output. On aarch64 Linux the link is
`-nostdlib`: the supplied objects, then Concrete's entry object, entered at its `_start`.
Darwin links the supplied objects and the SDK's `libSystem.tbd`. The trace also records
the SDK reexports read implicitly by the linker, in traversal order. The linked
Mach-O uses the host's `/usr/lib/dyld` and `/usr/lib/libSystem.B.dylib`.
The typed link job records these inputs. The image theorems still take the named
platform premises, including the loader and runtime premises. On aarch64
Linux, `concrete verify` in a development checkout re-checks the LCB image and its image-validated
receipt, and has the Lean kernel check the image (the release audit); with `--compiled`, and in the installed
`verify-image`, compiled code makes the check and the verdict says that no kernel did.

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
